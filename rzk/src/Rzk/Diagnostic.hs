{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

-- | Structured diagnostics for parse errors, type errors, warnings, and holes.
-- The language server maps checker diagnostics to LSP diagnostics. The CLI
-- emits diagnostics as JSON with @rzk typecheck --json@.
--
-- Locations give the source node's line and column when available, otherwise
-- the nearest enclosing position retained by the checker.
module Rzk.Diagnostic where

import           Data.Aeson           (ToJSON (..), Value (String), object,
                                       (.=))
import           Data.Char            (isDigit)
import           Data.List            (intercalate)
import qualified Data.Text            as T
import           Text.Read            (readMaybe)

import           Language.Rzk.Foil.Names (TModality (Id))
import qualified Rzk.Check             as NbE
import           Rzk.TypeCheck

-- | Diagnostic severity, mirroring the usual LSP levels.
data Severity
  = SeverityError
  | SeverityWarning
  | SeverityInformation
  | SeverityHint
  deriving (Eq, Show)

-- | A structured diagnostic. Independent of any editor protocol: the LSP maps
-- it to its own @Diagnostic@, and the CLI serialises it as JSON.
--
-- == JSON wire format (@rzk typecheck --json@)
--
-- This is a stable format that downstream tools (e.g. richer LSP hovers) pin
-- to. Each diagnostic is an object:
--
-- > { "severity": "error" | "warning" | "information" | "hint"
-- > , "code":     <string>           -- e.g. "parse-error", "hole", "TypeErrorUnify"
-- > , "location": { "file": <string|null>, "line": <int|null>, "column": <int|null> } | null
-- > , "message":  <string>           -- human-facing prose (the CLI/LSP display text)
-- > , "fixes":    [<QuickFix>]       -- omitted when there is no suggested edit
-- > , "hole":     <HoleData> | null  -- present only for hole diagnostics (see 'HoleData')
-- > }
--
-- The @message@ field is kept for back-compat (the LSP and the CLI human mode
-- use it). Structured consumers should read the @hole@ object instead of
-- parsing @message@. For non-hole diagnostics @hole@ is @null@.
data Diagnostic = Diagnostic
  { diagnosticSeverity :: Severity
  , diagnosticCode     :: String            -- ^ stable category, e.g. @\"TypeErrorUnify\"@ or @\"hole\"@
  , diagnosticLocation :: Maybe LocationInfo -- ^ file and source range when available
  , diagnosticMessage  :: String
  , diagnosticHole     :: Maybe HoleData     -- ^ structured hole payload ('Nothing' for type errors)
  } deriving (Eq, Show)

-- | The structured payload of a hole diagnostic: the goal and local context as
-- already-rendered display strings (the same strings the LSP/CLI show, i.e.
-- @show@ = @printTree@ on the underlying terms). Consumers render hole panels
-- from these fields directly, without parsing the human-facing @message@.
--
-- == JSON wire format
--
-- > { "name":     <string|null>                 -- the ?name, if the hole was named
-- > , "goal":     <string>                       -- the expected type (the goal)
-- > , "shape":    { "binder": <string>, "tope": <string> } | null
-- > , "termVars": [ <entry>, ... ]
-- > , "cubeVars": [ <entry>, ... ]
-- > , "topes":    [ <string>, ... ]              -- tope assumptions in force (excludes ⊤)
-- > , "topeInfo": [ { "tope": <string>, <modal> }, ... ]  -- all tope assumptions
-- > }
--
-- where an @<entry>@ is @{ "name": <string>, "type": <string>, <modal> }@ and
-- @<modal>@ is @"modality": <string>, "locks": <string>, "accessible": <bool>@:
-- the declared modality, the locks accumulated since, and whether the entry
-- can be used at the hole. An inaccessible tope is not in force, so it appears
-- in @topeInfo@ but not in @topes@.
--
-- Notes for consumers:
--
-- * @shape@ is non-null only for a shape-restricted /argument/ goal, where the
--   goal reads @(binder : goal | tope)@. For an /extension/ type the boundary is
--   already part of @goal@ (a restricted type @A [ … ↦ … ]@), and @shape@ is
--   @null@ — read the boundary out of @goal@.
-- * @cubeVars@ names can be patterns like @\"(t, s)\"@ (pair-pattern binders);
--   they are display strings, not single identifiers.
data HoleData = HoleData
  { holeDataName     :: Maybe String           -- ^ the @?name@, if named
  , holeDataGoal     :: String                 -- ^ the goal (expected type)
  , holeDataShape    :: Maybe (String, String) -- ^ (binder, tope) for a shape-argument goal
  , holeDataTermVars :: [HoleDataEntry]
  , holeDataCubeVars :: [HoleDataEntry]
  , holeDataTopes    :: [HoleDataTope]
  } deriving (Eq, Show)

data HoleDataEntry = HoleDataEntry
  { holeDataEntryName :: String
  , holeDataEntryType :: String
  , holeDataEntryMode :: HoleModalData
  } deriving (Eq, Show)

data HoleDataTope = HoleDataTope
  { holeDataTopeValue :: String
  , holeDataTopeMode  :: HoleModalData
  } deriving (Eq, Show)

data HoleModalData = HoleModalData
  { holeModalModality   :: String
  , holeModalLocks      :: String
  , holeModalAccessible :: Bool
  } deriving (Eq, Show)

instance ToJSON Severity where
  toJSON = String . \case
    SeverityError       -> "error"
    SeverityWarning     -> "warning"
    SeverityInformation -> "information"
    SeverityHint        -> "hint"

-- | Encode a location as JSON. A plain helper rather than a @ToJSON@ instance,
-- to avoid an orphan instance ('LocationInfo' is defined in "Rzk.Location").
locationToJSON :: LocationInfo -> Value
locationToJSON (LocationInfo path line column) = object
  [ "file" .= path
  , "line" .= line
  , "column" .= column
  ]

-- | A single replacement in the diagnostic's file. Positions are one-based
-- and the end is exclusive, as in 'LocationInfo'.
data QuickFix = QuickFix
  { fixTitle       :: T.Text
  , fixStart       :: (Int, Int)
  , fixEnd         :: (Int, Int)
  , fixReplacement :: T.Text
  } deriving (Eq, Show)

instance ToJSON QuickFix where
  toJSON QuickFix{..} = object
    [ "title" .= fixTitle
    , "range" .= object ["start" .= fixStart, "end" .= fixEnd]
    , "replacement" .= fixReplacement
    ]

instance ToJSON Diagnostic where
  toJSON d = diagnosticJSON d []

diagnosticJSON :: Diagnostic -> [QuickFix] -> Value
diagnosticJSON Diagnostic{..} fixes = object $
    [ "severity" .= diagnosticSeverity
    , "code"     .= diagnosticCode
    , "location" .= fmap locationToJSON diagnosticLocation
    , "message"  .= diagnosticMessage
    , "hole"     .= diagnosticHole
    ] <> ["fixes" .= fixes | not (null fixes)]

instance ToJSON HoleData where
  toJSON HoleData{..} = object
    [ "name"     .= holeDataName
    , "goal"     .= holeDataGoal
    , "shape"    .= fmap shapeToJSON holeDataShape
    , "termVars" .= map entryToJSON holeDataTermVars
    , "cubeVars" .= map entryToJSON holeDataCubeVars
    , "topes"    .= [ holeDataTopeValue t | t <- holeDataTopes
                    , holeModalAccessible (holeDataTopeMode t) ]
    , "topeInfo" .= map topeToJSON holeDataTopes
    ]
    where
      shapeToJSON (binder, tope) = object [ "binder" .= binder, "tope" .= tope ]
      entryToJSON HoleDataEntry{..} = object
        [ "name" .= holeDataEntryName, "type" .= holeDataEntryType
        , "modality" .= holeModalModality holeDataEntryMode
        , "locks" .= holeModalLocks holeDataEntryMode
        , "accessible" .= holeModalAccessible holeDataEntryMode
        ]
      topeToJSON HoleDataTope{..} = object
        [ "tope" .= holeDataTopeValue
        , "modality" .= holeModalModality holeDataTopeMode
        , "locks" .= holeModalLocks holeDataTopeMode
        , "accessible" .= holeModalAccessible holeDataTopeMode
        ]

-- | A stable tag for a type error, used as its diagnostic code. Independent of
-- the variable type, so it survives the scoped-error unfolding.
typeErrorTag :: TypeError n -> String
typeErrorTag = \case
  TypeErrorOther{}                 -> "TypeErrorOther"
  TypeErrorRSTT{}                  -> "TypeErrorRSTT"
  TypeErrorSchematic{}             -> "TypeErrorSchematic"
  TypeErrorUnify{}                 -> "TypeErrorUnify"
  TypeErrorUnifyTerms{}            -> "TypeErrorUnifyTerms"
  TypeErrorNotPair{}               -> "TypeErrorNotPair"
  TypeErrorNotModal{}              -> "TypeErrorNotModal"
  TypeErrorModalityMismatch{}      -> "TypeErrorModalityMismatch"
  TypeErrorUnaccessibleVar{}       -> "TypeErrorUnaccessibleVar"
  TypeErrorNotTypeInModal{}        -> "TypeErrorNotTypeInModal"
  TypeErrorNotFunction{}           -> "TypeErrorNotFunction"
  TypeErrorUnexpectedLambda{}      -> "TypeErrorUnexpectedLambda"
  TypeErrorUnexpectedPair{}        -> "TypeErrorUnexpectedPair"
  TypeErrorUnexpectedRefl{}        -> "TypeErrorUnexpectedRefl"
  TypeErrorCannotInferBareLambda{} -> "TypeErrorCannotInferBareLambda"
  TypeErrorCannotInferBareRefl{}   -> "TypeErrorCannotInferBareRefl"
  TypeErrorCannotInferHole{}       -> "TypeErrorCannotInferHole"
  TypeErrorUnsolvedHole{}          -> "TypeErrorUnsolvedHole"
  TypeErrorUnboundInfix{}          -> "TypeErrorUnboundInfix"
  TypeErrorUnboundGreaterEqual     -> "TypeErrorUnboundGreaterEqual"
  TypeErrorPointEquality           -> "TypeErrorPointEquality"
  TypeErrorUndefined{}             -> "TypeErrorUndefined"
  TypeErrorTopeNotSatisfied{}      -> "TypeErrorTopeNotSatisfied"
  TypeErrorTopeContextDisjoint{}   -> "TypeErrorTopeContextDisjoint"
  TypeErrorTopesNotEquivalent{}    -> "TypeErrorTopesNotEquivalent"
  TypeErrorInvalidArgumentType{}   -> "TypeErrorInvalidArgumentType"
  TypeErrorDuplicateTopLevel{}     -> "TypeErrorDuplicateTopLevel"
  TypeErrorUnusedVariable{}        -> "TypeErrorUnusedVariable"
  TypeErrorUnusedUsedVariables{}   -> "TypeErrorUnusedUsedVariables"
  TypeErrorImplicitAssumption{}    -> "TypeErrorImplicitAssumption"
  TypeErrorNotIntervalCube{}       -> "TypeErrorNotIntervalCube"
  TypeErrorRepeatedBinder{}        -> "TypeErrorRepeatedBinder"
  TypeErrorMatchScrutineeNotData{} -> "TypeErrorMatchScrutineeNotData"
  TypeErrorMatchCannotInfer{}      -> "TypeErrorMatchCannotInfer"
  TypeErrorMatchMissingBranch{}    -> "TypeErrorMatchMissingBranch"
  TypeErrorMatchDuplicateBranch{}  -> "TypeErrorMatchDuplicateBranch"
  TypeErrorMatchUnknownBranch{}    -> "TypeErrorMatchUnknownBranch"
  TypeErrorMatchBranchArity{}      -> "TypeErrorMatchBranchArity"
  TypeErrorReascribedTypeMismatch{} -> "TypeErrorReascribedTypeMismatch"

-- | The tag of a type error.
--
-- An error carries the context it was raised in, so there are no binder layers to
-- peel: the old representation nested the error one Inc deeper at every binder.
typeErrorTagInScopedContext :: TypeErrorInScopedContext -> String
typeErrorTagInScopedContext (TypeErrorInScopedContext _ctx err) = typeErrorTag err

-- | The source location of a type error (the enclosing command's line).
locationOfTypeError :: TypeErrorInScopedContext -> Maybe LocationInfo
locationOfTypeError (TypeErrorInScopedContext ctx _err) = ctxLocation ctx

-- | An input failed before parsing. The path can be an unmatched pattern.
diagnoseInputError :: FilePath -> String -> Diagnostic
diagnoseInputError path message = Diagnostic
  { diagnosticSeverity = SeverityError
  , diagnosticCode     = "input-error"
  , diagnosticLocation = Just (fileLocation path)
  , diagnosticMessage  = message
  , diagnosticHole     = Nothing
  }

-- | Keep the source name even when the parser reports only end of file.
diagnoseParseError :: FilePath -> String -> Diagnostic
diagnoseParseError path message = Diagnostic
  { diagnosticSeverity = SeverityError
  , diagnosticCode     = "parse-error"
  , diagnosticLocation = Just (fileLocation path)
      { locationLine = fst <$> position, locationColumn = snd <$> position }
  , diagnosticMessage  = description
  , diagnosticHole     = Nothing
  }
  where
    -- The layout header points to the next token, and the remaining tokens
    -- may include a later lexer error. Keep just the unmatched delimiter.
    (position, description) = case words (takeWhile (/= '\n') message) of
      "syntax" : "error" : rest -> (readPosition rest, message)
      "Layout" : details -> case dropWhile (/= "found") details of
        found@("found" : _ : rest) -> (readPosition rest, "Layout error: " <> unwords found)
        _ -> (Nothing, message)
      _ -> (Nothing, message)
    readPosition :: [String] -> Maybe (Int, Int)
    readPosition ("at" : "line" : line : "column" : column : _) =
      (,) <$> readMaybe (takeWhile isDigit line) <*> readMaybe (takeWhile isDigit column)
    readPosition _ = Nothing

-- | A structured diagnostic for a type error. The message is the usual
-- formatted error text; severity is always 'SeverityError'.
diagnoseTypeError :: OutputDirection -> TypeErrorInScopedContext -> Diagnostic
diagnoseTypeError dir err = Diagnostic
  { diagnosticSeverity = SeverityError
  , diagnosticCode     = typeErrorTagInScopedContext err
  , diagnosticLocation = locationOfTypeError err
  , diagnosticMessage  = ppTypeErrorInScopedContext dir err
  , diagnosticHole     = Nothing
  }

-- | A checker warning as a diagnostic: warning severity, with the warning's
-- constructor name as the stable code (like 'diagnoseTypeError' does for
-- errors).
diagnoseCheckWarning :: CheckWarning -> Diagnostic
diagnoseCheckWarning (LargeInductiveTypeWarning dataName conName loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "LargeInductiveTypeWarning"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      "large inductive type: a field of constructor " <> show conName
        <> " stores a universe; predicatively " <> show dataName
        <> " lives above U"
  , diagnosticHole     = Nothing
  }
diagnoseCheckWarning (MetaPrefixWarning defName usedName supplied required rule loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = case rule of
      MetaPrefixBoth       -> "MetaPrefixWarning"
      MetaPrefixStrictOnly -> "MetaPrefixWarningStrictOnly"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      "meta-parameter layer: " <> show usedName <> " is used with "
        <> show supplied <> " of its " <> show required
        <> " meta-prefix arguments"
        <> (case rule of
              MetaPrefixBoth       -> " at an object-level position"
              MetaPrefixStrictOnly -> " outside another declaration's meta prefix")
        <> " (in " <> show defName <> ")"
  , diagnosticHole     = Nothing
  }

diagnoseCheckWarning (RSTTScopeWarning extension feature loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode = case extension of
      RSTTModal -> "RSTTModalWarning"
      RSTTInterval -> "RSTTIntervalWarning"
      RSTTInductive -> "RSTTInductiveWarning"
      RSTTShapeDependency -> "RSTTShapeDependencyWarning"
      RSTTUnsupported -> "RSTTSyntaxWarning"
      RSTTSchematic -> "RSTTSchematicWarning"
  , diagnosticLocation = loc
  , diagnosticMessage = feature <> " is outside RSTT"
  , diagnosticHole = Nothing
  }
diagnoseCheckWarning (RSTTIncompleteWarning reason loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode = "RSTTIncompleteWarning"
  , diagnosticLocation = loc
  , diagnosticMessage = reason
  , diagnosticHole = Nothing
  }
diagnoseCheckWarning (RSTTHoleWarning loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode = "RSTTHoleWarning"
  , diagnosticLocation = loc
  , diagnosticMessage = "RSTT fragment check has an unfinished obligation"
  , diagnosticHole = Nothing
  }
diagnoseCheckWarning (OverhangWarning what tope topes loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "OverhangWarning"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      what <> " overhangs the local tope context: " <> tope
        <> " does not entail " <> intercalate " ∧ " topes
  , diagnosticHole     = Nothing
  }

diagnoseCheckWarning (TopeFamilyDomainWarning family domain loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "TopeFamilyDomainWarning"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      "tope family " <> family
        <> " is not included in its declared domain " <> domain
        <> "; it is read as its intersection with the domain"
  , diagnosticHole     = Nothing
  }

diagnoseCheckWarning (FreeStandingRestrictionWarning defName ty use loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "FreeStandingRestrictionWarning"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      "free-standing restriction assumed at " <> place <> ": " <> ty
        <> " (in " <> show defName <> ")"
  , diagnosticHole     = Nothing
  }
  where
    place = case use of
      UseBinder    -> "a binder"
      UseMotive    -> "an eliminator motive"
      UseData      -> "a type passed as data"
      UseIdentity  -> "the type of an identity type"
      UseConcluded -> "a concluded type, off the spine of codomains"
diagnoseCheckWarning (MetaBinderWarning defName varName ty loc) = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "MetaBinderWarning"
  , diagnosticLocation = loc
  , diagnosticMessage  =
      "schematic binder inside a term: " <> show varName <> " : " <> ty
        <> " is bound below the parameter prefix (in " <> show defName <> ")"
  , diagnosticHole     = Nothing
  }

-- | A checker warning as a human-readable line (the CLI).
ppCheckWarning :: CheckWarning -> String
ppCheckWarning = ("Warning: " <>) . diagnosticMessage . diagnoseCheckWarning

-- | The stable tag of a warning (its diagnostic code), used to match
-- @warnings@ in fixtures; sharing the definition keeps the two from
-- drifting apart.
checkWarningTag :: CheckWarning -> String
checkWarningTag = diagnosticCode . diagnoseCheckWarning

-- | A structured diagnostic for a hole, carrying the hole's goal and local
-- context. A hole is an unfilled obligation, so it is a 'SeverityWarning' —
-- mirroring Agda's yellow \"unsolved\" highlight, and visible in the editor's
-- problems panel (unlike 'SeverityHint', which editors render almost
-- invisibly). Finished work still rejects holes outright: the strict default
-- of @rzk typecheck@ reports them as errors (cf. Agda's @--safe@).
diagnoseHole :: HoleInfo -> Diagnostic
diagnoseHole hole = Diagnostic
  { diagnosticSeverity = SeverityWarning
  , diagnosticCode     = "hole"
  , diagnosticLocation = holeLocation hole
  , diagnosticMessage  = ppHoleInfo hole
  , diagnosticHole     = Just (holeData hole)
  }

-- | The structured payload of a hole: its goal and local context rendered to
-- display strings (the same rendering 'ppHoleInfo' uses, but kept as separate
-- fields rather than concatenated into prose). See 'HoleData'.
holeData :: HoleInfo -> HoleData
holeData HoleInfo{..} = HoleData
  { holeDataName     = fmap show holeName
  , holeDataGoal     = show holeGoal
  , holeDataShape    = fmap (\(s, tope) -> (show s, show tope)) holeGoalShape
  , holeDataTermVars = map entry holeTermVars
  , holeDataCubeVars = map entry holeCubeVars
  , holeDataTopes    = map topeEntry holeTopes
  }
  where
    entry e = HoleDataEntry
      { holeDataEntryName = show (holeEntryName e)
      , holeDataEntryType = show (holeEntryType e)
      , holeDataEntryMode = modalData (holeEntryMode e)
      }
    topeEntry e = HoleDataTope
      { holeDataTopeValue = show (holeTopeValue e)
      , holeDataTopeMode = modalData (holeTopeMode e)
      }
-- | The checker-independent diagnostic view of NbE's results.
diagnoseNbE :: NbE.Checked -> [Diagnostic]
diagnoseNbE (NbE.Checked _ _ errors warnings hints holes) =
  [ diagnostic SeverityError (NbE.errorTag e) (NbE.errorLocation e) (NbE.ppErrorInContext e)
  | e <- errors ]
  <> [ diagnostic SeverityWarning (NbE.warningTag w) (NbE.warningLocation w) (NbE.ppWarning w)
     | w <- warnings ]
  <> [ diagnostic SeverityHint (NbE.hintTag h) (NbE.hintLocation h) (NbE.ppHint h) | h <- hints ]
  <> map nbeHole holes
  where
    diagnostic severity code loc message =
      Diagnostic severity code loc message Nothing
    nbeHole hole =
      (diagnostic SeverityWarning "hole" (NbE.holeLocation hole) (NbE.ppHoleInfo hole))
        { diagnosticHole = Just HoleData
            { holeDataName = show <$> NbE.holeName hole
            , holeDataGoal = NbE.holeGoal hole
            , holeDataShape = NbE.holeGoalShape hole
            , holeDataTermVars = map entry (NbE.holeTermVars hole)
            , holeDataCubeVars = map entry (NbE.holeCubeVars hole)
            , holeDataTopes = [ HoleDataTope tope (modalData mode)
                              | NbE.HoleContextEntry tope mode <- NbE.holeTopes hole ]
            }
        }
    entry (NbE.HoleContextEntry (name, ty) mode) = HoleDataEntry name ty (modalData mode)

-- | Both checkers now use the same source locations.
locationFromNbE :: NbE.LocationInfo -> LocationInfo
locationFromNbE = id

modalData :: HoleModalInfo -> HoleModalData
modalData mode = HoleModalData
  { holeModalModality = ppModality (holeItemModality mode)
  , holeModalLocks = ppModality (holeItemLocks mode)
  , holeModalAccessible = holeItemAccessible mode
  }

-- | Render a hole's goal and local context (the structured query) for display,
-- separating term variables, cube variables, and tope assumptions.
ppHoleInfo :: HoleInfo -> String
ppHoleInfo HoleInfo{..} = unlines $
  [ "Hole" <> maybe "" (\name -> " ?" <> show name) holeName
      <> maybe "" (\loc -> " at " <> ppLocationInfo loc) holeLocation
  , "  goal:"
  , "    " <> goalStr
  ]
  <> section "context" holeTermVars
  <> section "cube variables" holeCubeVars
  <> (if null holeTopes
        then []
        else "  tope context:"
          : [ "    " <> availability (holeItemAccessible (holeTopeMode entry))
                <> show (holeTopeValue entry) <> modalSuffix (holeTopeMode entry)
            | entry <- holeTopes ])
  where
    -- a shape goal reads (binder : cube | tope); otherwise just the type
    goalStr = case holeGoalShape of
      Nothing        -> show holeGoal
      Just (s, tope) -> "(" <> show s <> " : " <> show holeGoal <> " | " <> show tope <> ")"
    section title entries
      | null entries = []
      | otherwise = ("  " <> title <> ":")
          : [ "    " <> availability (holeItemAccessible (holeEntryMode e))
                <> show (holeEntryName e) <> " : " <> show (holeEntryType e)
                <> modalSuffix (holeEntryMode e)
            | e <- entries ]
    availability True  = ""
    availability False = "× "
    modalSuffix mode
      | holeItemModality mode == Id && holeItemLocks mode == Id = ""
      | otherwise =
          "  [modality: " <> ppModality (holeItemModality mode)
            <> ", locks: " <> ppModality (holeItemLocks mode) <> "]"

ppLocationInfo :: LocationInfo -> String
ppLocationInfo (LocationInfo mpath mline mcol) =
  maybe "<input>" id mpath
    <> maybe "" ((":" <>) . show) mline
    <> maybe "" ((":" <>) . show) mcol
