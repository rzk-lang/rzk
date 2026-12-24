{-# LANGUAGE OverloadedStrings #-}
-- | Tests for structured diagnostics (Rzk.Diagnostic): the severity/code/
-- location derived from a type error or a hole, and the JSON encoding consumed
-- by `rzk typecheck --json`.
module Rzk.DiagnosticSpec (spec) where

import           Control.Monad              (forM_)
import           Data.Aeson                 (encode)
import qualified Data.ByteString.Lazy.Char8 as BL8
import           Data.List                  (isInfixOf)
import qualified Data.Text                  as T

import qualified Language.Rzk.Syntax        as Rzk
import qualified Rzk.Check                 as NbE
import           Rzk.Diagnostic
import           Rzk.Main                   (typecheckString, typecheckStringSafe)
import           Rzk.Parse                  (parseWithDiagnostics)
import           Rzk.QuickFix               (quickFixes)
import           Rzk.TypeCheck

import           Test.Hspec

-- | All diagnostics for a module, in lenient hole mode (type errors as errors,
-- holes as hints) — the same set `rzk typecheck --json` emits.
diagnose :: T.Text -> [Diagnostic]
diagnose src =
  case Rzk.parseModule src of
    Left err -> error ("parse error: " <> T.unpack err)
    Right m  -> case typecheckModulesWithHoles [("<test>", m)] of
      Left err -> [diagnoseTypeError BottomUp err]
      Right (checked, holes) ->
        map (diagnoseTypeError BottomUp) (checkedErrors checked) ++ map diagnoseHole holes

diagnoseWithNbE :: T.Text -> [Diagnostic]
diagnoseWithNbE src =
  case Rzk.parseModule src of
    Left err -> error ("parse error: " <> T.unpack err)
    Right m -> diagnoseNbE $ NbE.checkModules options [("<test>", m)]
  where
    options = NbE.defaultOptions { NbE.optVerbosity = NbE.Silent, NbE.optHoles = NbE.HolesDeferred }

spec :: Spec
spec = do
  describe "parse errors" $ do
    let source body = "#lang rzk-1\n#def f (t s : 2) : TOPE := (" <> body <> ")\n"
        parse body = parseWithDiagnostics "example.rzk" (source body)
        check body start end message = parse body >>= either
          (\d -> do
            diagnosticCode d `shouldBe` "parse-error"
            diagnosticLocation d `shouldBe` Just
              (atRange (Just ((2, start), (2, end))) (fileLocation "example.rzk"))
            diagnosticMessage d `shouldContain` message)
          (const (expectationFailure "Expected a parse error"))
    it "reports the offending token in string and Playground checks" $ do
      let src = source "t - s"
          expected = Left "lexical error at line 2, column 31: unexpected `-'"
      typecheckString src `shouldBe` expected
      typecheckStringSafe src `shouldReturn` expected
    it "returns a Playground error for an unmatched closing delimiter" $ do
      typecheckStringSafe "#lang rzk-1\n#check U)\n" `shouldReturn`
        Left "Layout error: found ) at line 2, column 9 without an explicit layout block."
    it "marks a failed token from its start" $ do
      check "1 - t" 31 32 "unexpected `-'"
      check "t < s" 31 32 "unexpected `<'"
    it "identifies the whole unsupported spelling" $ do
      check "t >= s" 31 33 "unexpected `>='"
      check "t \\land s" 31 36 "conjunction of topes"
      check "t \\landscape s" 31 32 "before `\\'"
    it "points to a comparison missing its right operand" $ do
      check "t ≤" 31 32 "expected a right operand after `≤'"
      check "t <=" 31 33 "expected a right operand after `<='"
    it "preserves a syntax error before a later lexical error" $
      check "t ; -" 31 32 "before `;'"
    it "uses the location of the unmatched delimiter even with more input" $
      check "t ≤ s)) U" 35 36 "found ) at line 2, column 35"
    it "leaves symbolic names for the checker" $
      forM_ ["~t", "t+s", "t + s", "t − s", "t ≥ s", "comp-is-segal", "t -> s",
             "\\land -> land", "t -- -\n  "] $ \body ->
        parse body >>= either (expectationFailure . diagnosticMessage) (const (pure ()))

  -- Adapted from work-diagonal in Nikolai Kudasov's VeHa tutorial.
  describe "the diagonal of an unfinished square" $ do
    let cell = T.unlines
          [ "#lang rzk-1"
          , "#data Cell := lo | hi"
          , "  | edge (t : 2) : Cell [t === 0_2 |-> lo, t === 1_2 |-> hi]"
          ]
        faces = T.unlines
          [ "  Cell [s === 0_2 |-> edge t, s === 1_2 |-> hi,"
          , "        t === 0_2 |-> edge s, t === 1_2 |-> hi]"
          , "  := ?square"
          ]
        square = cell <> "#define square ((t, s) : 2 * 2) :\n" <> faces
        diagonal = T.unlines
          [ "#define diagonal : (t : 2) -> Cell [t === 0_2 |-> lo, t === 1_2 |-> hi]"
          , "  := \\ t -> square (t, t)"
          ]
        checkBoth src codes = do
          map diagnosticCode (diagnose src) `shouldBe` codes
          map diagnosticCode (diagnoseWithNbE src) `shouldBe` codes

    it "reports only the hole when the endpoints agree" $
      checkBoth (square <> diagonal) ["hole"]

    it "uses the declared faces even when the whole function is a hole" $
      checkBoth (cell <> "#define square : ((t, s) : 2 * 2) ->\n" <> faces <> diagonal) ["hole"]

    it "rejects an unrelated application at the first endpoint" $
      checkBoth (square <> T.unlines
        [ "#postulate f : 2 -> Cell"
        , "#define bad : (t : 2) -> Cell [t === 0_2 |-> f t]"
        , "  := \\ t -> square (t, t)"
        ]) ["TypeErrorUnifyTerms", "hole"]

  -- The second guard in the minimum function from rzk-lang/rzk#142.
  describe "an unbound ≥ in infix position" $ do
    let checkBoth src codes = do
          map diagnosticCode (diagnose src) `shouldBe` codes
          map diagnosticCode (diagnoseWithNbE src) `shouldBe` codes
        minimumDef = "#def min (A : U) (σ : 2 → A) : (2 × 2) → A\n"
             <> "  := \\ (t , s) → recOR ( t ≤ s ↦ σ t , t ≥ s ↦ σ s)\n"
    it "reports the operator before trying to apply the left operand" $
      checkBoth ("#lang rzk-1\n" <> minimumDef) ["TypeErrorUnboundGreaterEqual"]
    it "respects a local binding" $
      checkBoth "#lang rzk-1\n#def apply (f : Unit → Unit → Unit) (≥ : Unit) : Unit := f ≥ unit\n" []
    it "respects a top-level binding" $
      checkBoth "#lang rzk-1\n#def ≥ : Unit := unit\n#postulate f : Unit → Unit → Unit\n#check f ≥ unit : Unit\n" []
    it "leaves an ordinary undefined name alone" $
      checkBoth "#lang rzk-1\n#check ≥ : Unit\n" ["TypeErrorUndefined"]

  describe "unbound symbols in infix position" $ do
    let source body = "#lang rzk-1\n" <> body <> "\n"
        both body f = forM_ [diagnose, diagnoseWithNbE] $ \checker ->
          f (checker (source body))
    -- Nikolai Kudasov's example: inferring t first would compare U with CUBE.
    forM_ [ ("+", "(x +) y"), ("−", "(x −) y"), ("≠", "(x ≠) y")
          , ("∘", "(x ∘) y"), ("⊕", "(x ⊕) y"), ("==", "≡")
          , ("&&", "∧"), ("∗", "×")
          ] $ \(op, hint) ->
      it ("reports " <> T.unpack op <> " at its own range without a fix") $ do
        let body = "#def le (t s : 2) : TOPE := t " <> op <> " s"
        both body $ \ds -> do
          map diagnosticCode ds `shouldBe` ["TypeErrorUnboundInfix"]
          forM_ ds $ \d -> do
            diagnosticMessage d `shouldContain` ("undefined variable: " <> T.unpack op)
            diagnosticMessage d `shouldContain` hint
            diagnosticMessage d `shouldContain` ("t " <> T.unpack op <> " s")
            diagnosticMessage d `shouldNotContain` "?#"
            (diagnosticLocation d >>= locationColumn) `shouldBe` Just 31
            (diagnosticLocation d >>= locationEnd) `shouldBe` Just (2, 31 + T.length op)
            quickFixes (source body) d `shouldBe` []
    it "respects local and top-level bindings" $ do
      both "#def test (f : Unit → Unit → Unit) (+ : Unit) : Unit := f + unit" $ \ds ->
        map diagnosticCode ds `shouldBe` []
      both "#def + (a b : Unit) : Unit := a\n#check + unit unit : Unit" $ \ds ->
        map diagnosticCode ds `shouldBe` []
    it "leaves ordinary names, holes and prefix uses alone" $ do
      both "#def test (t s : Unit) : Unit := t missing s" $ \ds ->
        map diagnosticCode ds `shouldBe` ["TypeErrorNotFunction"]
      both "#def test (f : Unit → Unit → Unit) : Unit := f ?op unit" $ \ds ->
        map diagnosticCode ds `shouldBe` ["hole"]
      forM_ ["+ unit unit", "~t", "t-s", "t+s"] $ \term ->
        both ("#check " <> term <> " : Unit") $ \ds ->
          map diagnosticCode ds `shouldBe` ["TypeErrorUndefined"]

  describe "quick fixes" $ do
    let fixes checker src = concatMap (quickFixes src) (checker src)
        def body = "#lang rzk-1\n#def le (t s : 2) : TOPE := " <> body <> "\n"
    -- Nikolai Kudasov's example of confusing identity and tope equality.
    forM_ [("classic", diagnose), ("NbE", diagnoseWithNbE)] $ \(name, checker) ->
      describe ("point equality with " <> name) $ do
        it "changes only the equals sign between points" $ do
          let src = def "s = t"
          map diagnosticCode (checker src) `shouldBe` ["TypeErrorPointEquality"]
          fixes checker src `shouldBe` [QuickFix "Use ≡ for point equality" (2, 31) (2, 32) "≡"]
          checker (def "s ≡ t") `shouldBe` []
          checker (def "s === t") `shouldBe` []
        it "keeps the operands and layout in a restriction" $ do
          let src op = "#lang rzk-1\n#postulate f : (s : 2 | (s ⊓ s)\n\t" <> op <> " 0₂) → Unit\n"
          fixes checker (src "=") `shouldBe` [QuickFix "Use ≡ for point equality" (3, 9) (3, 10) "≡"]
          checker (src "≡") `shouldBe` []
        it "skips equals signs in comments" $
          fixes checker (def "s {- = -} = t") `shouldBe` [QuickFix "Use ≡ for point equality" (2, 39) (2, 40) "≡"]
        it "requires two compatible points and a tope context" $ do
          forM_ ["s = unit", "s = 0ᵢ", "s =_{2} t", "s = missing", "s = ?x", "?x = s", "unit = unit", "s = (t , s)"] $ \body ->
            fixes checker (def body) `shouldBe` []
          fixes checker "#lang rzk-1\n#def eq (s t : 2) : U := s = t\n" `shouldBe` []
          checker "#lang rzk-1\n#def eq (x y : Unit) : U := x = y\n" `shouldBe` []
    it "swaps the operands at the exact source range in both checkers" $ do
      let src = def "t ≥ s"
          expected = [QuickFix "Swap operands and use ≤" (2, 29) (2, 34) "s ≤ t"]
      fixes diagnose src `shouldBe` expected
      fixes diagnoseWithNbE src `shouldBe` expected
    it "keeps parentheses, including across lines and tabs" $ do
      let src = "#lang rzk-1\n#def le (t s : 2) : TOPE :=\n\t(t ⊓ s) ≥\n\t(t ⊔ s)\n"
      map fixReplacement (fixes diagnoseWithNbE src) `shouldBe` ["(t ⊔ s) ≤ (t ⊓ s)"]
    it "does not drop comments or edit a partial application" $ do
      fixes diagnose (def "t {- keep -} ≥ s") `shouldBe` []
      fixes diagnose (def "t ≥ s t") `shouldBe` []
      fixes diagnose (def "t ⊔ s ≥ t") `shouldBe` []
    it "offers the simplification suggested by NbE" $ do
      let src = "#lang rzk-1\n#def test : (t : 2 | (\\ (s : 2) → TOP) t) → TOPE := \\ _ → TOP\n"
      case fixes diagnoseWithNbE src of
        [fix] -> do
          (fixStart fix, fixEnd fix) `shouldBe` ((2, 13), (2, 42))
          diagnoseWithNbE ("#lang rzk-1\n#def test : " <> fixReplacement fix <> " → TOPE := \\ _ → TOP\n") `shouldBe` []
        other -> expectationFailure (show other)

    it "keeps the body of a lambda and edits only its binder" $ do
      let src = "#lang rzk-1\n#def all : 2 → TOPE := \\ _ → TOP\n"
             <> "#def test : (t : all) → Unit := \\ (t : 2 | all t) → unit\n"
      map fixReplacement (fixes diagnoseWithNbE src) `shouldBe` ["(t : all)"]

  describe "diagnostic ranges" $ do
    let src = "#lang rzk-1\n#define bad : Unit :=\n  Unit →\n  Unit -- comment\n"
        loc = (fileLocation "<test>")
          { locationLine = Just 3
          , locationColumn = Just 3
          , locationEnd = Just (4, 7)
          }
    it "marks a multiline type mismatch in the classic checker" $
      map diagnosticLocation (diagnose src) `shouldBe` [Just loc]
    it "marks a multiline type mismatch in the NbE checker" $
      map diagnosticLocation (diagnoseWithNbE src) `shouldBe` [Just loc]

  describe "diagnoseNbE" $ do
    it "uses the shared severity, code, and location fields" $ do
      case diagnoseWithNbE "#lang rzk-1\n#define bad : Unit := missing\n" of
        [d] -> do
          diagnosticSeverity d `shouldBe` SeverityError
          diagnosticCode d `shouldBe` "TypeErrorUndefined"
          diagnosticLocation d `shouldBe`
            Just (fileLocation "<test>")
              { locationLine = Just 2
              , locationColumn = Just 23
              , locationEnd = Just (2, 30)
              }
          diagnosticHole d `shouldBe` Nothing
        ds -> expectationFailure ("expected one NbE error, got " <> show ds)

    it "keeps inaccessible bindings and faces in the structured payload" $ do
      let src = "#lang rzk-1\n\
                \#def g : (i : 2 | i === 0_2) -> _op Unit\n\
                \  := \\ i -> mod _op ?goal\n"
      case diagnoseWithNbE src of
        [d] -> case diagnosticHole d of
          Just hd -> do
            diagnosticSeverity d `shouldBe` SeverityWarning
            diagnosticCode d `shouldBe` "hole"
            holeDataName hd `shouldBe` Just "goal"
            holeDataGoal hd `shouldBe` "Unit"
            holeDataShape hd `shouldBe` Nothing
            let locked = HoleModalData "_id" "ᵒᵖ" False
            holeDataCubeVars hd `shouldContain` [HoleDataEntry "i" "2" locked]
            holeDataTopes hd `shouldContain` [HoleDataTope "i ≡ 0₂" locked]
            BL8.unpack (encode d) `shouldSatisfy` isInfixOf "\"topes\":[]"
          Nothing -> expectationFailure "expected a structured NbE hole payload"
        ds -> expectationFailure ("expected one NbE hole, got " <> show ds)

    it "records the face of a shape-restricted argument under a fresh binder" $ do
      let src = "#lang rzk-1\n\
                \#def g : (I : CUBE) -> (psi : I -> TOPE) -> (A : U) -> (a : (s : I | psi s) -> A) -> I -> A\n\
                \  := \\ I psi A a s -> a ?\n"
      case diagnoseWithNbE src of
        [d] -> case diagnosticHole d of
          Just hd -> do
            holeDataGoal hd `shouldBe` "I"
            case holeDataShape hd of
              Just (binder, tope) -> do
                binder `shouldNotBe` "s"
                tope `shouldBe` ("psi " <> binder)
              Nothing -> expectationFailure "expected a shape goal"
          Nothing -> expectationFailure "expected a structured NbE hole payload"
        ds -> expectationFailure ("expected one NbE hole, got " <> show ds)

    it "maps warnings and hints to their own severities" $ do
      let src = "#lang rzk-1\n\
                \#set-option \"render-hide-term\" = \"yes\"\n\
                \#def test : (t : 2 | (\\ (s : 2) → TOP) t) → TOPE := \\ _ → TOP\n"
      map (\d -> (diagnosticCode d, diagnosticSeverity d)) (diagnoseWithNbE src)
        `shouldBe` [("UnsupportedOptionWarning", SeverityWarning), ("SimplificationHint", SeverityHint)]

  describe "diagnoseTypeError" $ do
    it "produces an error-severity diagnostic with a stable code and a line" $ do
      case diagnose "#lang rzk-1\n#check U U : U\n" of
        [d] -> do
          diagnosticSeverity d `shouldBe` SeverityError
          diagnosticCode d `shouldBe` "TypeErrorNotFunction"
          (diagnosticLocation d >>= locationLine) `shouldBe` Just 2
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

  describe "diagnoseHole" $ do
    it "produces a warning-severity diagnostic carrying the goal" $ do
      case diagnose "#lang rzk-1\n#define g : (A : U) -> A -> A\n  := \\ A a -> ?goal\n" of
        [d] -> do
          diagnosticSeverity d `shouldBe` SeverityWarning
          diagnosticCode d `shouldBe` "hole"
          ("goal" `isInfixOf` diagnosticMessage d) `shouldBe` True
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "leaves ordinary identity context entries unmarked" $ do
      case diagnose "#lang rzk-1\n#define g : (A : U) -> A -> A\n  := \\ A a -> ?\n" of
        [d] -> do
          diagnosticMessage d `shouldSatisfy` isInfixOf "    A : U"
          diagnosticMessage d `shouldSatisfy` isInfixOf "    a : A"
          diagnosticMessage d `shouldNotSatisfy` isInfixOf "× "
          diagnosticMessage d `shouldNotSatisfy` isInfixOf "[modality:"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "marks inaccessible modal term and cube variables" $ do
      let src = "#lang rzk-1\n\
                \#def g (A : U) (B :_op U) (i :_op 2) : U := ?\n"
      case diagnose src of
        [d] -> do
          diagnosticMessage d `shouldSatisfy` isInfixOf "    A : U"
          diagnosticMessage d `shouldNotSatisfy` isInfixOf "× A : U"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "    × B : U  [modality: ᵒᵖ, locks: _id]"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "    × i : 2  [modality: ᵒᵖ, locks: _id]"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "keeps and marks a tope that is unavailable under a modal lock" $ do
      let src = "#lang rzk-1\n\
                \#def g : (i : 2 | i === 0_2) -> _op Unit\n\
                \  := \\ i -> mod _op ?\n"
      case diagnose src of
        [d] -> do
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "    × i : 2  [modality: _id, locks: ᵒᵖ]"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "    × i ≡ 0₂  [modality: _id, locks: ᵒᵖ]"
          -- the tope is not in force, so it is in topeInfo but not in topes
          let json = BL8.unpack (encode d)
          ("\"topes\":[]" `isInfixOf` json) `shouldBe` True
          ("\"accessible\":false" `isInfixOf` json) `shouldBe` True
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

  -- The structured hole payload (Rzk.Diagnostic.HoleData) exposes the goal and
  -- local context as separate rendered strings, so consumers (e.g. richer LSP
  -- hovers) need not parse the prose `message`. The pair-pattern example is
  -- reused from Rzk.HolesSpec so these assertions double as a regression that the
  -- restored binder names (t / s, not π₁ / π₂) survive into the JSON.
  describe "diagnoseHole structured payload" $ do
    let pairPattern =
          "#lang rzk-1\n\
          \#define test : (A : U) -> (x : A) -> ( (t , s) : 2 * 2 | s <= t ) -> A [ t === s |-> x ]\n\
          \  := \\ A x (t , s) -> ?\n"
    it "carries the goal, cube variables and topes as separate fields" $ do
      case diagnose pairPattern of
        [d] -> case diagnosticHole d of
          Just hd -> do
            holeDataName hd `shouldBe` Nothing
            holeDataShape hd `shouldBe` Nothing
            ("t \8801 s" `isInfixOf` holeDataGoal hd) `shouldBe` True   -- t ≡ s
            map holeDataEntryName (holeDataCubeVars hd) `shouldContain` ["(t, s)"]
            map holeDataTopeValue (holeDataTopes hd) `shouldContain` ["s \8804 t"] -- s ≤ t
          Nothing -> expectationFailure "expected a structured hole payload"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "encodes the structured hole object in JSON" $ do
      case diagnose pairPattern of
        [d] -> do
          let json = BL8.unpack (encode d)
          ("\"code\":\"hole\"" `isInfixOf` json) `shouldBe` True
          ("\"hole\":{" `isInfixOf` json) `shouldBe` True
          ("\"goal\":" `isInfixOf` json) `shouldBe` True
          ("\"cubeVars\":" `isInfixOf` json) `shouldBe` True
          ("\"topes\":[\"" `isInfixOf` json) `shouldBe` True   -- topes stay strings
          ("\"topeInfo\":[{" `isInfixOf` json) `shouldBe` True
          ("\"tope\":" `isInfixOf` json) `shouldBe` True
          ("\"modality\":" `isInfixOf` json) `shouldBe` True
          ("\"locks\":" `isInfixOf` json) `shouldBe` True
          ("\"accessible\":" `isInfixOf` json) `shouldBe` True
          -- restored binder names are present in the wire format
          ("(t, s)" `isInfixOf` json) `shouldBe` True
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

  describe "diagnoseTypeError modal context" $ do
    it "marks available and unavailable variables in an error context" $ do
      let src = "#lang rzk-1\n\
                \#def bad (A : U) (B :_op U) : U := B\n"
      case diagnose src of
        [d] -> do
          diagnosticMessage d `shouldSatisfy` isInfixOf "  A : U"
          diagnosticMessage d `shouldNotSatisfy` isInfixOf "× A : U"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "× B : U  [modality: ᵒᵖ, locks: _id]"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "variable B is inaccessible in the current modal context"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "declared modality: ᵒᵖ"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "current locks:      _id"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "distinguishes lambda and modal-introduction mismatches" $ do
      let lambdaSrc = "#lang rzk-1\n\
                      \#def bad : (A : U) -> A -> A := \\ (A :_op U) a -> a\n"
          introSrc = "#lang rzk-1\n\
                     \#def bad (A :_b U) (a :_b A) : _b A := mod _op a\n"
      case (diagnose lambdaSrc, diagnose introSrc) of
        ([lambdaErr], [introErr]) -> do
          diagnosticCode lambdaErr `shouldBe` "TypeErrorModalityMismatch"
          diagnosticMessage lambdaErr `shouldSatisfy`
            isInfixOf "modality mismatch in lambda parameter A"
          diagnosticMessage lambdaErr `shouldSatisfy`
            isInfixOf "expected from function type: _id"
          diagnosticMessage introErr `shouldSatisfy`
            isInfixOf "modality mismatch in modal introduction"
          diagnosticMessage introErr `shouldSatisfy`
            isInfixOf "expected by result type: ♭"
          diagnosticMessage introErr `shouldSatisfy`
            isInfixOf "written after `mod`:     ᵒᵖ"
        result -> expectationFailure ("expected one diagnostic for each source, got " <> show result)

    it "reports the value and type for a non-modal let-mod elimination" $ do
      let src = "#lang rzk-1\n\
                \#def bad (A : U) (x : A) : A := let mod _# y := x in y\n"
      case diagnose src of
        [d] -> do
          diagnosticCode d `shouldBe` "TypeErrorNotModal"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "cannot eliminate a non-modal value with `let mod ♯`"
          diagnosticMessage d `shouldSatisfy` isInfixOf "value: x"
          diagnosticMessage d `shouldSatisfy` isInfixOf "type:  A"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "reports the term and expected type for modal introduction" $ do
      case diagnose "#lang rzk-1\n#def bad : Unit := mod _op unit\n" of
        [d] -> do
          diagnosticCode d `shouldBe` "TypeErrorNotModal"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "cannot check modal introduction against a non-modal type"
          diagnosticMessage d `shouldSatisfy` isInfixOf "term: mod ᵒᵖ unit"
          diagnosticMessage d `shouldSatisfy` isInfixOf "expected type: Unit"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "reports the expected and actual modalities for let-mod elimination" $ do
      let src = "#lang rzk-1\n\
                \#def bad (A :_op U) (x : _op A) : _op A\n\
                \  := let mod _# a := x in mod _op a\n"
      case diagnose src of
        [d] -> do
          diagnosticCode d `shouldBe` "TypeErrorModalityMismatch"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "modality mismatch in modal elimination"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "expected by `let mod`: ♯"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "value's modality:     ᵒᵖ"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "reports the operand and its type when a modal type is ill-formed" $ do
      case diagnose "#lang rzk-1\n#def bad : U := _op unit\n" of
        [d] -> do
          diagnosticCode d `shouldBe` "TypeErrorNotTypeInModal"
          diagnosticMessage d `shouldSatisfy` isInfixOf "cannot form modal type ᵒᵖ unit"
          diagnosticMessage d `shouldSatisfy` isInfixOf "has type\n  Unit"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "but its type must be U, CUBE, or TOPE"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "uses the structured modality error when unifying function types" $ do
      let src = "#lang rzk-1\n\
                \#postulate f : ((X : U) -> U) -> Unit\n\
                \#postulate g : (X :_op U) -> U\n\
                \#def bad : Unit := f g\n"
      case diagnose src of
        [d] -> do
          diagnosticCode d `shouldBe` "TypeErrorModalityMismatch"
          diagnosticMessage d `shouldSatisfy`
            isInfixOf "cannot unify function types with different parameter modalities"
          diagnosticMessage d `shouldSatisfy` isInfixOf "expected: _id"
          diagnosticMessage d `shouldSatisfy` isInfixOf "actual:   ᵒᵖ"
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

  describe "JSON encoding" $ do
    it "encodes severity, code and message" $ do
      case diagnose "#lang rzk-1\n#check U U : U\n" of
        [d] -> do
          let json = BL8.unpack (encode d)
          ("\"severity\":\"error\"" `isInfixOf` json) `shouldBe` True
          ("\"code\":\"TypeErrorNotFunction\"" `isInfixOf` json) `shouldBe` True
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))

    it "emits a null hole field for a type-error diagnostic" $ do
      case diagnose "#lang rzk-1\n#check U U : U\n" of
        [d] -> do
          diagnosticHole d `shouldBe` Nothing
          ("\"hole\":null" `isInfixOf` BL8.unpack (encode d)) `shouldBe` True
        ds  -> expectationFailure ("expected one diagnostic, got " <> show (length ds))
