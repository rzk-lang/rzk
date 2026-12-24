{-# OPTIONS_GHC -Wno-partial-fields #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
module Rzk.TypeCheckSpec (spec) where

import           Control.Applicative      ((<|>))
import           Control.Monad            (forM, forM_, when)
import qualified Control.Monad.Foil       as Foil
import           Control.Monad.Free.Foil  (AST (..), ScopedAST (..))
import           Data.Aeson               (FromJSON (..), Value (Object), withObject,
                                           (.:), (.:?), (.!=))
import           Data.List                (isPrefixOf)
import qualified Data.Text                as T
import qualified Data.Text.IO             as T
import qualified Data.Yaml                as Yaml
import           System.Directory         (doesFileExist)
import           System.Environment       (lookupEnv)
import           System.FilePath          (dropExtension, (</>), takeDirectory,
                                           takeFileName)
import           System.FilePath.Glob     (compile, globDir1)

import           Language.Rzk.Foil.Names    (TModality (..))
import qualified Language.Rzk.Syntax        as Rzk
import qualified Rzk.Check                as Check
import qualified Rzk.Check.Display        as CheckDisplay
import qualified Rzk.Check.Syntax         as CheckSyntax
import qualified Rzk.Check.Value          as CheckValue
import           Rzk.Diagnostic           (checkWarningTag,
                                           locationOfTypeError,
                                           typeErrorTagInScopedContext)
import           Rzk.TypeCheck            (Context (..),
                                           LocationInfo (..),
                                           OutputDirection (..),
                                           Verbosity (..), checkedErrors,
                                           checkedModules, checkedWarnings,
                                           emptyContext, fileLocation, warningLocation,
                                           ppTypeErrorInScopedContext)

import           Test.Hspec

data Checker = Classic | NbE

data Range = Range
  { rangeFile  :: Maybe FilePath
  , rangeStart :: (Int, Int)
  , rangeEnd   :: (Int, Int)
  }

instance FromJSON Range where
  parseJSON = withObject "range" $ \o -> do
    start <- o .: "start"
    end <- o .: "end"
    when (any (< 1) [fst start, snd start, fst end, snd end] || end <= start) $
      fail "expected a non-empty range with one-based positions"
    Range <$> o .:? "file" <*> pure start <*> pure end

data ExpectedError = ExpectedError
  { errorTag     :: String
  , errorRange   :: Range
  , nbeErrorTag  :: String
  , nbeRange     :: Range
  }

instance FromJSON ExpectedError where
  parseJSON = withObject "error" $ \o -> do
    tag <- o .: "error_tag"
    range <- o .: "range"
    ExpectedError tag range
      <$> o .:? "nbe_error_tag" .!= tag
      <*> o .:? "nbe_range" .!= range

data ExpectedWarning = ExpectedWarning String Range

instance FromJSON ExpectedWarning where
  parseJSON = withObject "warning" $ \o ->
    ExpectedWarning <$> o .: "tag" <*> o .: "range"

data Outcome = Success | FirstError ExpectedError | Collect [ExpectedError]

data Expect = Expect
  { expectOutcome         :: Outcome
  , expectMessageContains :: [String]
  , expectRegressionFor   :: Maybe [String]
  , expectModules         :: Maybe [FilePath]
  , expectWarnings        :: Maybe [ExpectedWarning]
  , expectNbeWarnings     :: Maybe [ExpectedWarning]
  }

instance FromJSON Expect where
  parseJSON value@(Object o) = do
    status <- o .: "status"
    api <- o .:? "api" .!= "strict"
    outcome <- case (status :: String, api :: String) of
      ("ok", "strict")     -> pure Success
      ("ok", "collect")    -> pure Success
      ("error", "strict")  -> FirstError <$> parseJSON value
      ("error", "collect") -> do
        errors <- o .: "errors"
        when (null errors) $ fail "expected at least one collected error"
        pure (Collect errors)
      _ -> fail "expected status ok or error and api strict or collect"
    Expect outcome <$> o .:? "message_contains" .!= []
                   <*> o .:? "regression_for"
                   <*> o .:? "modules"
                   <*> o .:? "warnings"
                   <*> o .:? "nbe_warnings"
  parseJSON _ = fail "expected a fixture mapping"

casesRoot :: FilePath
casesRoot = "test/typecheck/cases"

-- | When running tests from a different cwd (e.g. some CI), set @RZK_TEST_ROOT@ to the @rzk/@ package directory.
resolveRoot :: IO FilePath
resolveRoot = do
  m <- lookupEnv "RZK_TEST_ROOT"
  case m of
    Just root | not (null root) -> pure root
    _                           -> pure "."

globExpectPaths :: FilePath -> IO [FilePath]
globExpectPaths root =
  globDir1 (compile "**/*.expect.yaml") (root </> casesRoot)

globDirExpectPaths :: FilePath -> IO [FilePath]
globDirExpectPaths root =
  globDir1 (compile "**/expect.yaml") (root </> casesRoot)

loadModules :: [(FilePath, FilePath)] -> IO (Either String [(FilePath, Rzk.Module)])
loadModules [] = pure (Right [])
loadModules ((relPath, absPath) : rest) = do
  txt <- T.readFile absPath
  case Rzk.parseModule txt of
    Left err -> pure $ Left (T.unpack err)
    Right m  -> fmap (fmap ((relPath, m) :)) $ loadModules rest

type Reported = (String, Maybe LocationInfo)

-- | In a multi-module fixture the file is part of the expectation too.
expectedLocation :: [FilePath] -> Range -> IO LocationInfo
expectedLocation paths Range{..} = do
  path <- case (paths, rangeFile) of
    ([p], Nothing) -> pure p
    (_, Just f) | [p] <- filter ((== f) . takeFileName) paths -> pure p
    _ -> fail "range.file must identify one of the fixture modules"
  let (line, column) = rangeStart
  pure (fileLocation path)
    { locationLine = Just line
    , locationColumn = Just column
    , locationEnd = Just rangeEnd
    }

assertErrors :: Checker -> [FilePath] -> Expect -> [(Reported, String)] -> Expectation
assertErrors checker paths Expect{..} errors = do
  let (expected, actual) = case expectOutcome of
        Success        -> ([], errors)
        FirstError err -> ([err], take 1 errors)
        Collect errs   -> (errs, errors)
  when (length actual /= length expected) $
    expectationFailure $ "expected " <> show (length expected) <> " errors, got "
      <> show (length actual) <> "\n" <> unlines (map snd actual)
  forM_ (zip expected actual) $ \(err, (got, msg)) -> do
    let (tag, range) = case checker of
          Classic -> (errorTag err, errorRange err)
          NbE     -> (nbeErrorTag err, nbeRange err)
    loc <- expectedLocation paths range
    when (got /= (tag, Just loc)) $
      expectationFailure $ "expected " <> show (tag, loc) <> "\ngot " <> show got <> "\n" <> msg
  case (checker, actual) of
    (Classic, (_, msg) : _) -> mapM_ (shouldContain msg) expectMessageContains
    _ -> pure ()

-- | Match tags together with their ranges, including repeated warnings.
assertWarnings :: [FilePath] -> Maybe [ExpectedWarning] -> [Reported] -> Expectation
assertWarnings _ Nothing _ = pure ()
assertWarnings paths (Just expected) actual = do
  want <- forM expected $ \(ExpectedWarning tag range) -> do
    loc <- expectedLocation paths range
    pure (tag, Just loc)
  actual `shouldMatchList` want

data CaseKind
  = PairedCase
      { pcExpectPath :: FilePath
      , pcRzkPath    :: FilePath
      , pcRelTitle   :: String
      }
  | DirCase
      { dcDir        :: FilePath
      , dcExpectPath :: FilePath
      , dcRelTitle   :: String
      }

relTitleFrom :: FilePath -> FilePath -> FilePath
relTitleFrom root absP
  | root == "."                 = absP
  | root `isPrefixOf` absP      = drop (length root + 1) absP
  | ("./" <> root) `isPrefixOf` absP = drop (length root + 3) absP
  | otherwise                   = absP

discoverCases :: FilePath -> IO [CaseKind]
discoverCases root = do
  paired <- globExpectPaths root
  let paired' = [ p | p <- paired, takeFileName p /= "expect.yaml" ]
  pairedKinds <- forM paired' $ \absExpect -> do
    let dir      = takeDirectory absExpect
        fname    = takeFileName absExpect
        baseName = dropExtension (dropExtension fname)
        absRzk   = dir </> baseName <> ".rzk"
        absRzkMd = dir </> baseName <> ".rzk.md"
    absChosen <- do
      rzkOk <- doesFileExist absRzk
      if rzkOk
        then pure absRzk
        else do
          mdOk <- doesFileExist absRzkMd
          if mdOk
            then pure absRzkMd
            else ioError $ userError $
              "Missing twin .rzk or .rzk.md for " <> absExpect
    pure PairedCase
      { pcExpectPath = absExpect
      , pcRzkPath    = absChosen
      , pcRelTitle   = relTitleFrom root absExpect
      }
  dirExpects <- globDirExpectPaths root
  dirKinds <- forM dirExpects $ \absExpect -> do
    let dir = takeDirectory absExpect
    pure DirCase
      { dcDir        = dir
      , dcExpectPath = absExpect
      , dcRelTitle   = relTitleFrom root absExpect
      }
  pure (pairedKinds ++ dirKinds)

runCase :: Checker -> CaseKind -> Expectation
runCase checker fixture = do
  root <- resolveRoot
  let path = case fixture of
        PairedCase{..} -> pcExpectPath
        DirCase{..}    -> dcExpectPath
  expect@Expect{..} <- Yaml.decodeFileThrow path
  let files = case fixture of
        PairedCase{..} -> [pcRzkPath]
        DirCase{..}    -> map (dcDir </>) (maybe ["input.rzk"] id expectModules)
      paths = map (relTitleFrom root) files
  mods <- loadModules (zip paths files) >>= either fail pure
  let check = assertErrors checker paths expect
      classicError err =
        ((typeErrorTagInScopedContext err, locationOfTypeError err), ppTypeErrorInScopedContext BottomUp err)
  case checker of
    Classic -> case checkedModules mods (emptyContext { ctxVerbosity = Silent }) of
      Left err -> case expectOutcome of
        Collect _ -> expectationFailure (ppTypeErrorInScopedContext BottomUp err)
        _         -> do
          check [classicError err]
          assertWarnings paths expectWarnings []
      Right (checked, _) -> do
        check (map classicError (checkedErrors checked))
        assertWarnings paths expectWarnings
          [ (checkWarningTag w, warningLocation w) | w <- checkedWarnings checked ]
    NbE -> do
      let (errors, warnings) = runNew mods
      check [ ((Check.errorTag e, Check.errorLocation e), Check.ppErrorInContext e) | e <- errors ]
      assertWarnings paths (expectNbeWarnings <|> expectWarnings)
        [ (Check.warningTag w, Check.warningLocation w) | w <- warnings ]

spec :: Spec
spec = describe "Typecheck fixtures" $ do
  it "discovers at least one case" $ do
    root <- resolveRoot
    ks <- discoverCases root
    (length ks > 0) `shouldBe` True
  describe "cases" $ do
    root <- runIO resolveRoot
    ks <- runIO (discoverCases root)
    mapM_ (\k -> it (caseTitle k) (runCase Classic k)) ks
  describe "cases under the new checker" $ do
    root <- runIO resolveRoot
    ks <- runIO (discoverCases root)
    mapM_ (\k -> it (caseTitle k) (runCase NbE k)) ks
  describe "data and match under the new checker" $ do
    forM_
      [ "happy-data-empty.rzk"
      , "happy-data-bool.rzk"
      , "happy-data-coprod.rzk"
      , "happy-data-directed-faces.rzk"
      , "happy-data-nat.rzk"
      , "happy-data-vec.rzk"
      , "happy-data-section.rzk"
      , "happy-data-rec-section.rzk"
      , "happy-match-basics.rzk"
      , "happy-match-indexed.rzk"
      , "happy-match-case-vec.rzk"
      , "happy-data-circle.rzk"
      , "happy-data-prop-trunc.rzk"
      , "happy-data-pushout.rzk"
      , "happy-data-eliminator-reascription.rzk"
      , "happy-data-hit-reascription.rzk" ] $ \name ->
        it name $ do
          root <- resolveRoot
          (errs, _) <- runNewFile (root </> casesRoot </> name)
          map Check.errorTag errs `shouldBe` []
    it "warns about a large inductive type" $ do
      root <- resolveRoot
      (errs, warnings) <- runNewFile (root </> casesRoot </> "happy-data-large-warning.rzk")
      map Check.errorTag errs `shouldBe` []
      map Check.warningTag warnings `shouldContain` ["LargeInductiveTypeWarning"]
    it "rejects non-strictly-positive and function-typed recursive fields" $ do
      (negativeErrs, _) <- runNewSource $ T.unlines
        [ "#lang rzk-1"
        , "#data bad := c (f : bad → bad)"
        ]
      (functionErrs, _) <- runNewSource $ T.unlines
        [ "#lang rzk-1"
        , "#data nat := zero | suc (n : nat)"
        , "#data w := node (f : nat → w)"
        ]
      map Check.errorTag negativeErrs `shouldBe` ["TypeErrorOther"]
      map Check.errorTag functionErrs `shouldBe` ["TypeErrorOther"]
    it "rejects a duplicate datatype name" $ do
      let src = T.unlines
            [ "#lang rzk-1"
            , "#data bool := false | true"
            , "#data bool := bottom | top"
            ]
      (errs, _) <- runNewSource src
      map Check.errorTag errs `shouldBe` ["TypeErrorDuplicateTopLevel"]
    forM_
      [ ("ill-match-cannot-infer.rzk", "TypeErrorMatchCannotInfer")
      , ("ill-match-branch-arity.rzk", "TypeErrorMatchBranchArity")
      , ("ill-match-missing-branch.rzk", "TypeErrorMatchMissingBranch")
      , ("ill-match-duplicate-branch.rzk", "TypeErrorMatchDuplicateBranch")
      , ("ill-match-unknown-branch.rzk", "TypeErrorMatchUnknownBranch")
      , ("ill-match-not-data.rzk", "TypeErrorMatchScrutineeNotData")
      , ("ill-data-eliminator-mismatch.rzk", "TypeErrorReascribedTypeMismatch")
      , ("ill-data-compute-mismatch.rzk", "TypeErrorReascribedTypeMismatch") ] $ \(name, tag) ->
        it name $ do
          root <- resolveRoot
          (errs, _) <- runNewFile (root </> casesRoot </> name)
          map Check.errorTag errs `shouldBe` [tag]
  it "collects an invalid unset option and a later error" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#unset-option \"frobnitz\""
          , "#def bad (A : U) : A → A := \\ _ → 0₂"
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> map Check.errorTag (fst (runNew [("<test>", m)]))
        `shouldBe` ["TypeErrorOther", "TypeErrorUnify"]
  it "records simplification hints in the hint log" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#def test : (t : 2 | (\\ s → TOP) t) → TOPE := \\ _ → TOP"
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> map Check.hintTag (runNewHints [("<test>", m)])
        `shouldBe` ["SimplificationHint"]
  it "warns when an option is ignored" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#set-option \"render-hide-term\" = \"yes\""
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> map Check.warningTag (snd (runNew [("<test>", m)]))
        `shouldBe` ["UnsupportedOptionWarning"]
  it "reports an invalid pair pattern with its pattern" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#def bad (A : U) : A → A := \\ (x, y) → x"
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> case fst (runNew [("<test>", m)]) of
        [err] -> do
          Check.errorTag err `shouldBe` "TypeErrorUnexpectedPairPattern"
          Check.ppErrorInContext err `shouldContain` "(x, y)"
        errs -> expectationFailure $
          "expected one pair-pattern error, got " <> show (map Check.errorTag errs)
  it "rejects unit patterns at non-unit types" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#def badLambda (A : U) (x : A) : A → A := \\ unit → x"
          , "#def badLet (A : U) (x : A) : A := let unit := x in x"
          , "#def badNested (A : U) : (Σ (x : A), A) → A := \\ (x, unit) → x"
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> case fst (runNew [("<test>", m)]) of
        errs@[_, _, _] -> do
          map Check.errorTag errs `shouldBe`
            replicate 3 "TypeErrorUnexpectedUnitPattern"
          mapM_ (\err -> Check.ppErrorInContext err `shouldContain` "unexpected unit pattern") errs
        errs -> expectationFailure $
          "expected three unit-pattern errors, got " <> show (map Check.errorTag errs)
  it "ignores cached types in hole and free-name queries" $ do
    let hole = CheckSyntax.Hole Nothing :: CheckSyntax.Core Foil.VoidS
        ann = CheckSyntax.Ann CheckSyntax.Unit hole
        recOr = CheckSyntax.RecOr [(CheckSyntax.TopeTop, CheckSyntax.Unit)]
          :: CheckSyntax.Core Foil.VoidS
    CheckSyntax.containsHole ann `shouldBe` False
    CheckSyntax.containsHole recOr `shouldBe` False
    CheckSyntax.freeNamesOf ann `shouldBe` []
    CheckSyntax.freeNamesOf recOr `shouldBe` []
    CheckSyntax.containsHole (CheckSyntax.Ann hole CheckSyntax.Unit) `shouldBe` True
    CheckSyntax.containsHole (CheckSyntax.TypeAsc CheckSyntax.Unit hole) `shouldBe` True
    CheckSyntax.containsHole
      (CheckSyntax.RecOr [(CheckSyntax.TopeTop, hole)]) `shouldBe` True
  it "displays a recOR before its type is attached" $ do
    let term = Node (CheckSyntax.RecOrF [(CheckSyntax.TopeTop, CheckSyntax.Unit)])
          :: CheckSyntax.Core Foil.VoidS
    CheckDisplay.ppCore (CheckDisplay.namingOfContext Check.emptyContext) term
      `shouldContain` "recOR"
  it "does not duplicate a neutral family's domain" $ do
    root <- resolveRoot
    let path = root </> casesRoot </> "ill-tope-family-domain-non-instance.rzk"
    txt <- T.readFile path
    case Rzk.parseModule txt of
      Left err -> expectationFailure (T.unpack err)
      Right m -> case fst (runNew [("<test>", m)]) of
        [err] -> do
          let msg = Check.ppErrorInContext err
          msg `shouldContain` "ψ t ∧ χ t"
          msg `shouldNotContain` "ψ t ∧ ψ t ∧ χ t"
        errs -> expectationFailure $
          "expected one family-domain error, got " <> show (map Check.errorTag errs)
  it "checks restricted codomains against the actual application" $ do
    let src = T.unlines
          [ "#lang rzk-1"
          , "#def const (A : U) (a : A) : (t : 2) → A := \\ t → a"
          , "#def good (A : U) (a : A) : (t : 2) → A [t ≡ 0₂ ↦ a] := const A a"
          , "#def bad (A : U) (a : A) (f : (t : 2) → A)"
          , "  : (t : 2) → A [t ≡ 0₂ ↦ a]"
          , "  := f"
          ]
    case Rzk.parseModule src of
      Left err -> expectationFailure (T.unpack err)
      Right m -> map Check.errorTag (fst (runNew [("<test>", m)]))
        `shouldBe` ["TypeErrorUnify"]
  it "uses the comparison subject in both variances" $ do
    let unit = CheckSyntax.Unit :: CheckSyntax.Core Foil.VoidS
        unitV = CheckValue.evalCore Foil.emptyScope Check.emptyContext unit
        restrictedV = CheckValue.evalCore Foil.emptyScope Check.emptyContext
          (CheckSyntax.TypeRestricted unit [(CheckSyntax.TopeTop, unit)])
    CheckValue.conv Foil.emptyScope
      (Check.withSubject (Just unit) Check.emptyContext) restrictedV unitV `shouldBe` True
    CheckValue.conv Foil.emptyScope
      (Check.withSubject (Just unit) (Check.withVariance Check.Contravariant Check.emptyContext))
      unitV restrictedV `shouldBe` True
  it "treats a missing cube shape as TOP" $ do
    let cubeV = CheckValue.evalCore Foil.emptyScope Check.emptyContext CheckSyntax.Cube2
        top = CheckValue.topShapeValue Foil.emptyScope cubeV
        topC = CheckValue.quoteIn Foil.emptyScope Check.emptyContext top
        family = CheckValue.evalCore Foil.emptyScope Check.emptyContext
          (CheckSyntax.TypeShape Id CheckSyntax.Cube2 Nothing)
        familyTop = CheckValue.evalCore Foil.emptyScope Check.emptyContext
          (CheckSyntax.TypeShape Id CheckSyntax.Cube2 (Just topC))
        piWith mshape = CheckValue.evalCore Foil.emptyScope Check.emptyContext $
          Foil.withFresh Foil.emptyScope $ \binder ->
            CheckSyntax.TypeFun Id CheckSyntax.Cube2 mshape
              (ScopedAST (CheckValue.singlePattern binder) CheckSyntax.Unit)
    CheckValue.conv Foil.emptyScope Check.emptyContext family familyTop `shouldBe` True
    CheckValue.conv Foil.emptyScope Check.emptyContext (piWith Nothing) (piWith (Just topC)) `shouldBe` True
  it "does not invent a shape for an ordinary domain" $ do
    let cubeV = CheckValue.evalCore Foil.emptyScope Check.emptyContext CheckSyntax.Cube2
        topC = CheckValue.quoteIn Foil.emptyScope Check.emptyContext
          (CheckValue.topShapeValue Foil.emptyScope cubeV)
        piWith mshape = CheckValue.evalCore Foil.emptyScope Check.emptyContext $
          Foil.withFresh Foil.emptyScope $ \binder ->
            CheckSyntax.TypeFun Id CheckSyntax.Universe mshape
              (ScopedAST (CheckValue.singlePattern binder) CheckSyntax.Unit)
    CheckValue.conv Foil.emptyScope Check.emptyContext (piWith Nothing) (piWith (Just topC)) `shouldBe` False
  it "compares opaque Π domain faces by congruence" $ do
    (errors, _) <- runNewSource $ T.unlines
      [ "#lang rzk-1"
      , "#define compare-opaque-shapes (phi : (s : II) -> TOPE)"
      , "  : (t : II | t === 0_2)"
      , "  -> (p : Sigma (_ : Unit), ((w : 1 | phi t) -> Unit))"
      , "  -> Sigma (_ : Unit), ((w : 1 | phi 0_2) -> Unit)"
      , "  := \\ t p -> p"
      ]
    map Check.errorTag errors `shouldBe` []

-- * The new checker

newOptions :: Check.Options
newOptions = Check.defaultOptions { Check.optVerbosity = Check.Silent }

-- | The outcome of a run under the new checker: the errors it reports, in
-- order, and its warnings.
runNew :: [(FilePath, Rzk.Module)] -> ([Check.ErrorInContext], [Check.Warning])
runNew ms = case Check.checkModules newOptions ms of
  Check.Checked _ _ errs warnings _ _ -> (errs, warnings)

runNewSource :: T.Text -> IO ([Check.ErrorInContext], [Check.Warning])
runNewSource src = case Rzk.parseModule src of
  Left err -> expectationFailure (T.unpack err) >> pure undefined
  Right m  -> pure (runNew [("<test>", m)])

runNewFile :: FilePath -> IO ([Check.ErrorInContext], [Check.Warning])
runNewFile path = T.readFile path >>= runNewSource

-- | The hints recorded by a run under the new checker.
runNewHints :: [(FilePath, Rzk.Module)] -> [Check.Hint]
runNewHints ms = case Check.checkModules newOptions ms of
  Check.Checked _ _ _ _ hints _ -> hints

caseTitle :: CaseKind -> String
caseTitle = \case
  PairedCase{..} -> pcRelTitle
  DirCase{..}    -> dcRelTitle
