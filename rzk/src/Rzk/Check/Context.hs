{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The typing context of the new checker: what every name in scope is, the
-- tope context, the direction of a comparison, the options, and the stack of
-- judgements kept for diagnostics.
--
-- Every entry holds values: the type of the name, and for a definition its
-- value, evaluated once. The context is also the evaluation context of
-- free-foil-NBE (the instance is in "Rzk.Check.Value"), so evaluation reads
-- definitions and topes from the same place the checker does.
module Rzk.Check.Context
  ( -- * Values
    Value
    -- * Pieces
  , Variance (..)
  , opposite
  , Verbosity (..)
  , LocationInfo (..)
  , atPosition
  , HoleMode (..)
  , Options (..)
  , RSTTSafeMode (..)
  , MetaPrefixSensitivity (..)
  , safeMode
  , safeEnabled
  , Position (..)
  , Validation (..)
  , Inspection (..)
  , Prefix (..)
  , Demand (..)
  , ShapeInput (..)
  , SafeModeContext (..)
  , defaultOptions
  , Approximation (..)
  , Unfolding (..)
    -- * Entries
  , EntryKind (..)
  , DataRole (..)
  , DataRoleKind (..)
  , ConSort (..)
  , ElimKind (..)
  , bumpDataRoleParams
  , Entry (..)
  , localEntry
  , Section (..)
    -- * Diagnostics
  , Action (..)
  , Diag (..)
  , emptyDiag
    -- * The context
  , Context (..)
  , ContextWithScope (..)
  , emptyContext
  , lookupEntry
  , lookupNamed
  , entriesInScope
  , enterPattern
  , insertEntry
  , withVariance
  , withSubject
  , lockContext
  ) where

import           Control.Monad.Foil          (DExt, Distinct, NameMap, Scope,
                                             sinkabilityProof)
import qualified Control.Monad.Foil          as Foil
import           Data.Map                    (Map)
import qualified Data.Map                    as Map

import qualified FreeFoil.NbE                as NbE
import           FreeFoil.NbE.Definitions    (Unfolding (..))

import           Language.Rzk.Foil.Names     (RzkPosition (..), TModality (..),
                                              VarIdent)
import           Rzk.Check.Foil.Extras       (mapNameMap, replaceName)
import           Rzk.Check.Modality         (comp)
import           Rzk.Check.Syntax
import           Rzk.Check.Topes             (Tope, TopeContext,
                                              applyModality, emptyTopeContext)
import           Rzk.TypeCheck.Context    (MetaPrefixSensitivity (..), RSTTSafeMode (..))
import           Rzk.Data.Role

-- * Values

-- | A value of the core: free-foil-NBE's, over the pattern binder and the
-- signature.
type Value = NbE.Value Pattern Sig

-- * Pieces

-- | The direction of a comparison: whether the expected side is the
-- supertype, the subtype, or neither.
data Variance = Covariant | Contravariant | Invariant
  deriving (Eq, Show)

opposite :: Variance -> Variance
opposite = \case
  Covariant     -> Contravariant
  Contravariant -> Covariant
  Invariant     -> Invariant

data Verbosity = Debug | Normal | Silent
  deriving (Eq, Ord, Show)

-- | Where a diagnostic points: the start of the declaration being checked,
-- narrowed to the sub-term as the checker descends into it.
data LocationInfo = LocationInfo
  { locationFilePath :: Maybe FilePath
  , locationLine     :: Maybe Int
  , locationColumn   :: Maybe Int
  } deriving (Eq, Show)

-- | Point a location at a position in the same file.
atPosition :: RzkPosition -> LocationInfo -> LocationInfo
atPosition pos loc = case rzkLineCol pos of
  Nothing          -> loc
  Just (line, col) -> loc { locationLine = Just line, locationColumn = Just col }

-- | How a user hole is treated.
data HoleMode
  = HolesAreErrors
    -- ^ reject an unsolved hole; the default for finished work and CI
  | HolesDeferred
    -- ^ record the goal and let the hole stand for a term of any type
  | HolesStructural
    -- ^ record the goal, but tolerate a mismatch only at a hole leaf of an
    -- otherwise matching structure
  deriving (Eq, Show)

-- | The options a run or a file sets.
data Options = Options
  { optVerbosity           :: Verbosity
    -- ^ how much progress and debugging output to print
  , optHoles               :: HoleMode
    -- ^ how to treat user holes
  , optHintLemmas          :: [VarIdent]
    -- ^ lemmas requested as hints; the new checker does not use them yet
  , optWarnOverhang        :: Bool
    -- ^ whether to warn when a face or guard overhangs the local context
  , optWarnTopeFamilyDomain :: Bool
    -- ^ whether to warn when a tope family needs its domain conjoined
  , optRSTTSafe            :: RSTTSafeMode
  , optRSTTSafeOverride    :: Maybe RSTTSafeMode
  , optMetaPrefix          :: MetaPrefixSensitivity
  , optWarnMetaBinder      :: Bool
  , optWarnFreeStandingRestriction :: Bool
  , optWarnShapeDependency :: Bool
  , optRender              :: Maybe String
    -- ^ the render backend, which the new checker accepts but does not run
  } deriving (Eq, Show)

-- | The default options.
--
-- >>> safeMode defaultOptions
-- RSTTSafeOff
defaultOptions :: Options
defaultOptions = Options
  { optVerbosity = Normal
  , optHoles = HolesAreErrors
  , optHintLemmas = []
  , optWarnOverhang = False
  , optWarnTopeFamilyDomain = True
  , optRSTTSafe = RSTTSafeOff
  , optRSTTSafeOverride = Nothing
  , optMetaPrefix = MetaPrefixStrict
  , optWarnMetaBinder = False
  , optWarnFreeStandingRestriction = False
  , optWarnShapeDependency = False
  , optRender = Nothing
  }

safeMode :: Options -> RSTTSafeMode
safeMode opts = maybe (optRSTTSafe opts) id (optRSTTSafeOverride opts)

safeEnabled :: Options -> Bool
safeEnabled = (/= RSTTSafeOff) . safeMode

-- | The exception for an immediate boundary is consumed by one restriction.
data Position = Concluded | Assumed | ShapeCodomain | TypeData deriving (Eq)
data Prefix = Allowed | StructuralOnly | Outside deriving (Eq)
data Demand = Signature | Argument | Object deriving (Eq)

data Inspection = Current | Dependency deriving (Eq)
data Validation = Validated | Rejected | Unfinished | Inductive deriving (Eq)

-- Positions in the declaration telescope and the enclosing sections,
-- numbered from the outside. Only scoped names identify occurrences.
data ShapeInput = ArgumentAt Int | SectionAt Int deriving (Eq)

data SafeModeContext n = SafeModeContext
  { safePosition :: Position
  , safePrefix :: Prefix
  , supplied :: Int
  , inspection :: Inspection
  , demand :: Demand
  , shapePoints :: [Foil.Name n]
  , shapeParameters :: [(Foil.Name n, ShapeInput)]
  , nextParameter :: Maybe Int
  }

instance Foil.Sinkable SafeModeContext where
  sinkabilityProof rename c = c
    { shapePoints = map rename (shapePoints c)
    , shapeParameters = [(rename x, slot) | (x, slot) <- shapeParameters c] }

-- | How conversion treats defined names. It starts in 'ApproxRigid',
-- which tries congruence for a shared head before unfolding it.
data Approximation
  = ApproxRigid
    -- ^ compare the arguments of a shared head, then try unfolding
  | ApproxFlex
    -- ^ request a comparison without unfolding
  | ApproxFull
    -- ^ compare the unfolded values after a failed congruence check
  deriving (Eq, Show)

-- * Entries

data EntryKind
  = EntryLocal
    -- ^ a local binder, not collected when a section closes
  | EntryAssumption
    -- ^ a section assumption, abstracted away when the section closes
  | EntryTopLevel
    -- ^ a definition or postulate that survives the section
  deriving (Eq, Show)

-- | What is known about a name in scope.
data Entry n = Entry
  { entryType     :: Value n
    -- ^ the type of the name
  , entryValue    :: Maybe (Value n)
    -- ^ the value of a definition, evaluated once; a glued value is made
    -- of it at every lookup
  , entryModality :: TModality
    -- ^ the modality at which the name was bound
  , entryLocks    :: TModality
    -- ^ locks accumulated since the name was bound
  , entryKind     :: EntryKind
    -- ^ whether the name is local, an assumption, or a top-level entry
  , entryName     :: Maybe VarIdent
    -- ^ the name the user wrote, for display
  , entryLocation :: Maybe LocationInfo
    -- ^ where the entry was introduced
  , entryUses     :: [Foil.Name n]
    -- ^ the variables a declaration says it uses
  , entryTypeCore  :: Maybe (Core n)
    -- ^ a top-level entry's type as elaborated, which closing a section
    -- reads its dependencies off and abstracts
  , entryValueCore :: Maybe (Core n)
    -- ^ a definition's body as elaborated
  , entryValidation :: Validation
  , entryShapeInputs :: Maybe [ShapeInput]
    -- ^ Actuals required to be independent of ambient points. Nothing
    -- means that the declaration's requirements could not be determined.
  , entryOptions :: Options
  , entryDataRole :: Maybe (DataRole n)
    -- ^ the entry's role in a @#data@ declaration, if any
  }

instance Foil.Sinkable Entry where
  sinkabilityProof rename entry = entry
    { entryType = Foil.sinkabilityProof rename (entryType entry)
    , entryValue = Foil.sinkabilityProof rename <$> entryValue entry
    , entryUses = map rename (entryUses entry)
    , entryTypeCore = Foil.sinkabilityProof rename <$> entryTypeCore entry
    , entryValueCore = Foil.sinkabilityProof rename <$> entryValueCore entry
    , entryDataRole = Foil.sinkabilityProof rename <$> entryDataRole entry
    }

-- | The entry of a local name of a type.
localEntry :: TModality -> Maybe VarIdent -> Maybe LocationInfo -> Value n -> Entry n
localEntry md mname loc ty = Entry
  { entryType = ty
  , entryValue = Nothing
  , entryModality = md
  , entryLocks = Id
  , entryKind = EntryLocal
  , entryName = mname
  , entryLocation = loc
  , entryUses = []
  , entryTypeCore = Nothing
  , entryValueCore = Nothing
  , entryValidation = Validated
  , entryShapeInputs = Just []
  , entryOptions = defaultOptions
  , entryDataRole = Nothing
  }

-- | An open section: its name, and the top-level entries made in it,
-- newest first. The module itself is an anonymous section, so that an
-- assumption outside any named section is abstracted at the end of the
-- module.
data Section n = Section
  { sectionName    :: Maybe String
  , sectionEntries :: [Foil.Name n]
  }

instance Foil.Sinkable Section where
  sinkabilityProof rename (Section name entries) = Section name (map rename entries)

sinkEntryValues :: DExt n l => NameMap n (Entry n) -> NameMap n (Entry l)
sinkEntryValues = Foil.sink1

-- * Diagnostics

-- | The judgement being performed, for the trace and the error report.
data Action n
  = ActionCheck (Raw n) (Value n)
    -- ^ check a raw term against a type value
  | ActionInfer (Raw n)
    -- ^ infer the type of a raw term
  | ActionConvert (Value n) (Value n)
    -- ^ compare an expected value with an actual one
  | ActionEntails [Tope n] (Tope n)
    -- ^ check that the listed context topes entail a goal
  | ActionEntailsUnion [Tope n] [Tope n]
    -- ^ check that the listed context topes are covered by a union
  | ActionCheckLetValue (Maybe VarIdent)
    -- ^ check or infer a local definition's value
  | ActionCloseSection (Maybe String)
    -- ^ close a named section, or the anonymous module section

instance Foil.Sinkable Action where
  sinkabilityProof rename = \case
    ActionCheck term ty -> ActionCheck (sinkabilityProof rename term) (sinkabilityProof rename ty)
    ActionInfer term -> ActionInfer (sinkabilityProof rename term)
    ActionConvert expected actual -> ActionConvert (sinkabilityProof rename expected) (sinkabilityProof rename actual)
    ActionEntails topes goal -> ActionEntails (map (sinkabilityProof rename) topes) (sinkabilityProof rename goal)
    ActionEntailsUnion topes goals -> ActionEntailsUnion (map (sinkabilityProof rename) topes) (map (sinkabilityProof rename) goals)
    ActionCheckLetValue name -> ActionCheckLetValue name
    ActionCloseSection name -> ActionCloseSection name

-- | What a full run keeps for its diagnostics: the stack of judgements.
data Diag n = Diag
  { diagActions :: [Action n]
    -- ^ the current judgements, innermost first
  , diagDepth   :: !Int
    -- ^ the number of nested judgements, used by the termination cap
  }

instance Foil.Sinkable Diag where
  sinkabilityProof rename (Diag actions depth) = Diag (map (sinkabilityProof rename) actions) depth

emptyDiag :: Diag n
emptyDiag = Diag [] 0

-- * The context

data Context n = Context
  { ctxEntries       :: NameMap n (Entry n)
    -- ^ total on the scope at which the context is used
  , ctxNamed         :: Map VarIdent (Foil.Name n)
    -- ^ the surface name of each entry that has one
  , ctxBound         :: [Foil.Name n]
    -- ^ every name in scope, most recently bound first
  , ctxTopes         :: TopeContext n
    -- ^ the assumed topes and their cached saturation
  , ctxVariance      :: Variance
    -- ^ the direction of the current comparison
  , ctxSubject       :: Maybe (Core n)
    -- ^ the actual term whose type is being compared, if there is one
  , ctxUnfolding     :: Unfolding
    -- ^ the side of a defined name that readback follows
  , ctxApproximation :: Approximation
    -- ^ the current glued-comparison strategy
  , ctxOptions       :: Options
    -- ^ options inherited from the run and source commands
  , ctxSafeMode      :: SafeModeContext n
  , ctxLocation      :: Maybe LocationInfo
    -- ^ the location narrowed to the current command and judgement
  , ctxSections      :: [Section n]
    -- ^ the open sections, innermost first
  , ctxDiag          :: Diag n
    -- ^ the stack of current judgements and its depth
  }

-- | A context together with the scope at which it is used. Semantic
-- operations take these separately; this pair is for the checker and its
-- diagnostics.
data ContextWithScope n = ContextWithScope (Scope n) (Context n)

-- | The empty context, with 'defaultOptions'. Conversion starts covariantly,
-- with definitions unfolded and the rigid approximation strategy.
--
-- >>> ctxVariance emptyContext
-- Covariant
-- >>> case ctxUnfolding emptyContext of { Unfolded -> True; Folded -> False }
-- True
-- >>> ctxApproximation emptyContext
-- ApproxRigid
emptyContext :: Context Foil.VoidS
emptyContext = Context
  { ctxEntries = Foil.emptyNameMap
  , ctxNamed = Map.empty
  , ctxBound = []
  , ctxTopes = emptyTopeContext
  , ctxVariance = Covariant
  , ctxSubject = Nothing
  , ctxUnfolding = Unfolded
  , ctxApproximation = ApproxRigid
  , ctxOptions = defaultOptions
  , ctxSafeMode = SafeModeContext TypeData Outside 0 Current Signature [] [] Nothing
  , ctxLocation = Nothing
  , ctxSections = []
  , ctxDiag = emptyDiag
  }

-- | What a name stands for. Total: every name in scope has an entry.
lookupEntry :: Foil.Name n -> Context n -> Entry n
lookupEntry name ctx = Foil.lookupName name (ctxEntries ctx)

lookupNamed :: VarIdent -> Context n -> Maybe (Foil.Name n)
lookupNamed name ctx = Map.lookup name (ctxNamed ctx)

-- | Every entry in scope, oldest binding first.
entriesInScope :: Context n -> [(Foil.Name n, Entry n)]
entriesInScope ctx = [ (name, lookupEntry name ctx) | name <- reverse (ctxBound ctx) ]

-- | Sink a context using an entry map that is already total at the extended
-- scope. A 'Context' cannot be 'Foil.Sinkable': sinking alone cannot supply
-- the entries required by that totality invariant.
sinkContextWithEntries :: DExt n l => NameMap l (Entry l) -> Context n -> Context l
sinkContextWithEntries entries ctx = Context
  { ctxEntries = entries
  , ctxNamed = sinkNamed (ctxNamed ctx)
  , ctxBound = sinkNames (ctxBound ctx)
  , ctxTopes = Foil.sink (ctxTopes ctx)
  , ctxVariance = ctxVariance ctx
  , ctxSubject = Foil.sink1 (ctxSubject ctx)
  , ctxUnfolding = ctxUnfolding ctx
  , ctxApproximation = ctxApproximation ctx
  , ctxOptions = ctxOptions ctx
  , ctxSafeMode = Foil.sink (ctxSafeMode ctx)
  , ctxLocation = ctxLocation ctx
  , ctxSections = Foil.sink1 (ctxSections ctx)
  , ctxDiag = Foil.sink (ctxDiag ctx)
  }

-- | Enter the scope of a pattern: record an entry for each of its names, in
-- binding order. The caller supplies the extended scope separately.
enterPattern
  :: (Distinct n, DExt n l)
  => Pattern n l -> [Entry l] -> Context n -> Context l
enterPattern pat entries ctx =
  (sinkContextWithEntries (Foil.addNameBinders pat entries (sinkEntryValues (ctxEntries ctx))) ctx)
  { ctxBound = reverse (map snd names) <> sinkNames (ctxBound ctx)
  , ctxNamed = foldr named (sinkNamed (ctxNamed ctx)) names
  }
  where
    names = patternNames pat
    named (Just x, name) = Map.insert x name
    named (Nothing, _)   = id

sinkNames :: DExt n l => [Foil.Name n] -> [Foil.Name l]
sinkNames = Foil.sink1

sinkNamed :: DExt n l => Map VarIdent (Foil.Name n) -> Map VarIdent (Foil.Name l)
sinkNamed = Foil.sink1

-- | Replace what a name stands for.
insertEntry :: Foil.Name n -> Entry n -> Context n -> Context n
insertEntry name entry ctx = ctx { ctxEntries = replaceName name entry (ctxEntries ctx) }

withVariance :: Variance -> Context n -> Context n
withVariance v ctx = ctx { ctxVariance = v }

-- | Set the actual term whose type is being compared.
withSubject :: Maybe (Core n) -> Context n -> Context n
withSubject term ctx = ctx { ctxSubject = term }

-- | Enter a lock after every local binder already in scope.
lockContext :: TModality -> Context n -> Context n
lockContext Id ctx = ctx
lockContext md ctx = ctx
  { ctxEntries = mapNameMap lock (ctxEntries ctx)
  , ctxTopes = applyModality md (ctxTopes ctx)
  }
  where
    lock entry
      | entryKind entry == EntryLocal = entry { entryLocks = comp (entryLocks entry) md }
      | otherwise = entry
