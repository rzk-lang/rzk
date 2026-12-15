{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Schematic formation follows "Rzk.TypeCheck.Schematic" and the parameter
-- layer of Kudasov, Sim, and Ahrens (Section 3.2). A definition may name a kind.
-- An actual parameter at U must instead denote an object type. We establish
-- the latter pointwise, without generalising a successful instance.
module Rzk.Check.Safe
  ( report, inspect, locally, argument, object, onSafe, Sort (..), classify
  , source, use, validation, fresh, branches, signature, uniform ) where

import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.Foil (DExt, Distinct)
import qualified Control.Monad.Foil as Foil
import Control.Monad.Free.Foil (AST (..), ScopedAST (..))
import Data.Bifoldable (bifoldMap)
import Rzk.Check.Syntax
import qualified FreeFoil.NbE as NbE
import Language.Rzk.Foil.Names (TModality (..))
import Rzk.Check.Context
import Rzk.Check.Error
import Rzk.Check.Monad
import Rzk.Check.Topes (emptyTopeContext, entailsBottom, entailsUnion, disjoint)
import Rzk.Check.Value

locally :: (SafeModeContext n -> SafeModeContext n) -> Check n a -> Check n a
locally f = localContext $ \ctx -> ctx { ctxSafeMode = f (ctxSafeMode ctx) }

report :: Distinct n => FragmentIssue -> String -> Check n ()
report issue msg = do
  phase <- asksContext (inspection . ctxSafeMode)
  when (phase == Current || issue `elem` [RSTTSchematicWarning, RSTTIncompleteWarning, RSTTHoleWarning, RSTTInductiveWarning]) $ do
    recordIssue issue msg
    mode <- asksContext (safeMode . ctxOptions)
    when (mode == RSTTSafeError) (failWith (TypeErrorRSTT msg))

-- An unfinished inspection aborts only that demand in warning mode.
inspect :: Distinct n => Check n () -> Check n ()
inspect action = attempt action >>= \case
  Right () -> pure ()
  Left err@(ErrorInContext _ TypeErrorRSTT{}) -> rethrow err
  Left (ErrorInContext _ (TypeErrorOther msg)) -> report RSTTIncompleteWarning msg
  Left _ -> report RSTTIncompleteWarning "Cannot complete the fragment check"

onSafe :: Distinct n => Check n () -> Check n ()
onSafe action = do
  enabled <- asksContext (safeEnabled . ctxOptions)
  when enabled (inspect action)

incomplete :: Distinct n => String -> Check n a
incomplete = failWith . TypeErrorOther

data Sort = ObjectType | ParameterKind | SchematicRule | Shape deriving (Eq, Show)

fresh :: Distinct n => TModality -> Value n -> Maybe (Value n)
      -> (forall l. DExt n l => Foil.Scope l -> Context l -> Value l -> Check l a)
      -> Check n a
fresh md dom shape k = do
  scope <- askScope
  ctx <- askContext
  underFreshVar scope ctx md dom shape $ \s c x ->
    inContext (ContextWithScope s c) (k s c (NbE.vvar x))

-- The caller has already checked ordinary typing. Check a family at a
-- fresh admissible index, and a dependent pair at its actual components.
argument :: Distinct n => Value n -> Value n -> Check n ()
argument ty v = locally (\c -> c { demand = Argument }) $ do
  inspectionStep
  scope <- askScope
  ctx <- askContext
  case force (stripRestrictions ty) of
    VUniverse -> object v
    VTypeFun env md a shape b ->
      fresh md a shape $ \s c x ->
        argument (codomainAt s c (Foil.sink env) b x) (appValue s c (Foil.sink v) x)
    VTypeSigma env _ a b -> do
      let x = firstValueIn scope ctx v
      argument a x
      argument (codomainAt scope ctx env b x) (secondValueIn scope ctx v)
    VAnn{} -> branches (stripRestrictions ty) (\a -> argument a v)
    VHole{} -> incomplete "Unknown argument domain"
    _ -> pure ()

-- An open signature must keep one kind in all reachable branches.
-- Ordinary parameters already have a kind by their binding contract.
signature :: Distinct n => Value n -> Check n ()
signature ty = onSafe $ do
  expected <- asksContext (demand . ctxSafeMode)
  case (expected, force ty) of
    (Signature, VAnn{}) -> classify ty >> pure ()
    _ -> pure ()

object :: Distinct n => Value n -> Check n ()
object v = locally (\c -> c { demand = Object }) $ do
  sort <- classify v
  unless (sort == ObjectType) $
    report RSTTSchematicWarning ("Expected an object type, got " <> show sort)

classify :: Distinct n => Value n -> Check n Sort
classify v = do
  inspectionStep
  scope <- askScope
  ctx <- askContext
  case force v of
    VUniverse -> pure ParameterKind
    VUniverseCube -> pure ParameterKind
    VUniverseTope -> pure ParameterKind
    VTypeShape{} -> pure ParameterKind
    VTypeUnit -> pure ObjectType
    VTypeFun env md a shape b -> do
      d <- classify a
      r <- fresh md a shape $ \s c x -> classify (codomainAt s c (Foil.sink env) b x)
      case (d, r) of
        (ObjectType, ObjectType) -> pure ObjectType
        (Shape, ObjectType) -> pure ObjectType
        (_, ParameterKind) -> pure ParameterKind
        (_, Shape) -> incomplete "A cube family is not an object type"
        _ -> pure SchematicRule
    VTypeSigma env md a b -> do
      d <- classify a
      r <- fresh md a Nothing $ \s c x -> classify (codomainAt s c (Foil.sink env) b x)
      pure (if d == ObjectType && r == ObjectType then ObjectType else ParameterKind)
    VTypeId _ (Just a) _ -> object a >> pure ObjectType
    VTypeRestricted base faces -> do
      forM_ faces $ \(guard, value) ->
        underTope (topeOf scope ctx guard) (argument base value)
      classify base
    VCube2 -> pure Shape
    VCubeUnit -> pure Shape
    VCubeProduct{} -> pure Shape
    VRecBottom | entailsBottom (ctxTopes ctx) -> pure ObjectType
    _ -> spine Kind v $ \origin result ty -> case origin of
      Reduced -> classify result
      Parameter -> case force (stripRestrictions ty) of
        VUniverse -> pure ObjectType
        VUniverseCube -> pure Shape
        VUniverseTope -> pure Shape
        _ -> incomplete "No schematic contract for the neutral type"

-- Only a parameter (or a trusted postulate) supplies a contract. A
-- concrete branch must be inspected after the entire elimination spine.
data Origin = Parameter | Reduced

-- A schematic prefix affects both obligations and permissions. When
-- branches disagree, neither answer is safe to use as a permission.
data Question a where
  Kind :: Question Sort
  Uniform :: Eq a => a -> Question a

uniform :: (Distinct n, Eq a) => a -> Value n -> (Value n -> Check n a) -> Check n a
uniform ordinary ty visit = spine (Uniform ordinary) ty $ \origin result _ ->
  case origin of
    Parameter -> pure ordinary
    Reduced -> visit result

agree :: Distinct n => Question a -> String -> a -> a -> Check n a
agree Kind msg a b
  | a == b = pure a
  | otherwise = report RSTTSchematicWarning msg >> pure ParameterKind
agree (Uniform _) _ a b
  | a == b = pure a
  | otherwise = incomplete "The schematic prefix varies across live cases"

type Continuation n a = Origin -> Value n -> Value n -> Check n a

-- Reconstruct each elimination type from its principal term. Only the
-- checked case itself needs its annotation. The continuation runs in the
-- branch context, so later domains see the refined result of earlier steps.
spine :: Distinct n => Question a -> Value n -> Continuation n a -> Check n a
spine question v k = do
  inspectionStep
  ctx <- askContext
  scope <- askScope
  case force v of
    VAnn term ty | VRecOr alternatives <- force term -> do
      let guards = [(topeOf scope ctx g, b) | (g,b) <- alternatives]
          topes = ctxTopes ctx
      unless (entailsUnion topes (map fst guards)) $
        incomplete "Missing cover for a schematic case"
      answers <- sequence
        [ underTope g $ do
            guarded <- askContext
            resume question b (NbE.refine scope guarded ty) k
        | (g,b) <- guards, not (disjoint topes g) ]
      case answers of
        [] | entailsBottom topes -> case question of
          Kind -> pure ObjectType
          Uniform ordinary -> pure ordinary
        [] -> incomplete "No live branch in a schematic case"
        s : rest -> foldM (agree question "Case split between different schematic kinds") s rest
    VAnn term _ -> spine question term k
    NbE.VVar x -> case lookupEntry x ctx of
      entry | Nothing <- entryDataRole entry, Nothing <- entryValue entry ->
        contract question v (entryType entry) k
      -- Inductives are outside safe mode. In the standalone prefix
      -- check an opaque data head introduces no schematic parameter.
      entry | Just _ <- entryDataRole entry, Uniform ordinary <- question -> pure ordinary
      _ -> incomplete "No schematic contract for this declaration"
    VApp f a -> spine question f $ \origin fun ty -> do
      c <- askContext
      let arg = NbE.refine scope c a
      case piOf ty of
        Just (Pi env _ dom shape ret) -> do
          enabled <- asksContext (safeEnabled . ctxOptions)
          when enabled (argument dom arg)
          forM_ shape $ \p -> unless (entailsValue scope c (appValue scope c p arg)) $
            incomplete "Cannot establish the shape of a schematic argument"
          advance question origin (appValue scope c fun arg) (codomainAt scope c env ret arg) k
        Nothing | Just Family{} <- familyOf ty ->
          advance question origin (appValue scope c fun arg) topeUniverse k
        _ -> incomplete "Cannot recover a schematic function domain"
    VFirst p -> spine question p $ \origin pair ty -> do
      c <- askContext
      case sigmaOf ty of
        Just (Sigma _ _ a _) -> advance question origin (firstValueIn scope c pair) a k
        _ -> incomplete "Cannot recover the first projection type"
    VSecond p -> spine question p $ \origin pair ty -> do
      c <- askContext
      case sigmaOf ty of
        Just (Sigma env _ _ b) ->
          advance question origin (secondValueIn scope c pair)
            (codomainAt scope c env b (firstValueIn scope c pair)) k
        _ -> incomplete "Cannot recover the second projection type"
    VIdJ a x motive d y p -> spine question p $ \origin proof _ -> do
      c <- askContext
      let ty = appValue scope c (appValue scope c motive y) proof
      case origin of
        Parameter -> incomplete "A neutral identity elimination has no type-family contract"
        Reduced -> resume question (idJValueIn scope c a x motive d y proof) ty k
    _ -> incomplete "Cannot establish schematic formation"

advance :: Distinct n => Question a -> Origin -> Value n -> Value n -> Continuation n a -> Check n a
advance question Parameter = contract question
advance question Reduced = resume question

resume :: Distinct n => Question a -> Value n -> Value n -> Continuation n a -> Check n a
resume question v ty k = do
  s <- askScope
  c <- askContext
  let value = NbE.refine s c v
  case asNeutral (NbE.fromWhnf (force value)) of
    Just _ -> spine question value k
    Nothing -> k Reduced value ty

-- A partial boundary does not cover the parameter. Check every possible
-- refinement as well as the contract away from the listed faces.
contract :: Distinct n => Question a -> Value n -> Value n -> Continuation n a -> Check n a
contract question v ty k = do
  s <- askScope
  c <- askContext
  result <- k Parameter v ty
  forM_ (restrictionsOf ty) $ \(g, b) -> do
    let guard = topeOf s c g
    unless (disjoint (ctxTopes c) guard) $ underTope guard $ do
      branch <- resume question b (stripRestrictions ty) k
      _ <- agree question "A boundary changes the schematic kind" result branch
      pure ()
  pure result

-- | An unchecked entry retains a lazy replay of its own elaboration, with
-- the original scope and no caller topes. Only a use demands this result.
-- This also checks annotations that are absent from the elaborated core.
validation :: Check n a -> Check n (Validation, Maybe [ShapeInput])
validation replay = do
  scope <- askScope
  ctx <- askContext
  issues <- commandIssues
  inputs <- shapeInputs
  let opts = ctxOptions ctx
      isolated = ctx
        { ctxTopes = emptyTopeContext
        , ctxOptions = opts { optRSTTSafeOverride = Just RSTTSafeError, optVerbosity = Silent }
        , ctxSafeMode = (ctxSafeMode ctx) { inspection = Dependency }
        }
      result = case runCheck (ContextWithScope scope isolated) replay of
        (Right _, _) -> Validated
        (_, logs) | RSTTIncompleteWarning `elem` map fst (logIssues logs) -> Unfinished
        _ -> Rejected
      status | not (safeEnabled opts) = result
             | null issues = Validated
             | otherwise = Rejected
      -- A later caller may enable just the shape advisory. Recover the
      -- earlier declaration's requirements lazily, without caller topes.
      shapeContext = ctx
        { ctxTopes = emptyTopeContext
        , ctxOptions = opts { optWarnShapeDependency = True, optMetaPrefix = MetaPrefixOff
                            , optVerbosity = Silent }
        }
      requirements
        | safeEnabled opts || optWarnShapeDependency opts =
            if RSTTIncompleteWarning `elem` issues then Nothing else inputs
        | otherwise = case runCheck (ContextWithScope scope shapeContext) replay of
            (Right _, logs) | RSTTIncompleteWarning `notElem` map fst (logIssues logs) ->
              logShapeInputs logs
            _ -> Nothing
  pure (status, requirements)

use :: Distinct n => Entry n -> Check n ()
use e = onSafe $ case entryDataRole e of
  Just _ -> report RSTTInductiveWarning "Inductive declaration outside RSTT"
  Nothing -> case entryValidation e of
    Validated -> pure ()
    Rejected -> report RSTTSchematicWarning ("Invalid dependency" <> maybe "" ((" " <>) . show) (entryName e))
    Inductive -> report RSTTInductiveWarning "Inductive declaration outside RSTT"
    Unfinished -> incomplete "Schematic dependency check incomplete"

-- | Allow-list the written syntax before elaboration can erase a branch,
-- an annotation, or a match. Name uses are checked at resolved variables.
source :: forall n. Distinct n => Raw n -> Check n ()
source term = onSafe $ do
  ctx <- askContext
  let visit :: Raw l -> Check n ()
      visit (Var _) = pure ()
      visit t@(RawNode sig) = localContext narrow $ case sig of
        UniverseF -> pure ()
        UniverseCubeF -> pure ()
        UniverseTopeF -> pure ()
        CubeUnitF -> pure ()
        CubeUnitStarF -> pure ()
        Cube2F -> pure ()
        Cube2_0F -> pure ()
        Cube2_1F -> pure ()
        CubeProductF{} -> children
        TopeTopF -> pure ()
        TopeBottomF -> pure ()
        TopeEQF{} -> children
        TopeLEQF{} -> children
        TopeAndF{} -> children
        TopeOrF{} -> children
        RecBottomF -> pure ()
        RecOrF{} -> children
        TypeFunF Id _ _ _ -> children
        TypeSigmaF Id _ _ -> children
        TypeIdF{} -> children
        AppF Id _ _ -> children
        LetF{} -> children
        LambdaF Nothing _ -> children
        LambdaF (Just (Param Id _ _)) _ -> children
        PairF Id _ _ -> children
        FirstF{} -> children
        SecondF{} -> children
        ReflF{} -> children
        IdJF{} -> children
        UnitF -> pure ()
        TypeUnitF -> pure ()
        TypeAscF{} -> children
        TypeRestrictedF{} -> children
        HoleF{} -> pure ()
        MatchF{} -> report RSTTInductiveWarning "Inductive match outside RSTT"
        CubeIF -> interval
        CubeI_0F -> interval
        CubeI_1F -> interval
        CubeFlipF{} -> interval
        CubeUnflipF{} -> interval
        TopeInvF{} -> interval
        TopeUninvF{} -> interval
        TypeFunF{} -> modal
        TypeSigmaF{} -> modal
        LambdaF{} -> report RSTTModalWarning "Modal lambda binder outside RSTT"
        TypeModalF{} -> modal
        ModAppF{} -> modal
        LetModF{} -> modal
        CubeSupF{} -> report RSTTSyntaxWarning "The cube supremum (sup) is outside RSTT"
        CubeInfF{} -> report RSTTSyntaxWarning "The cube infimum (inf) is outside RSTT"
        _ -> report RSTTSyntaxWarning "Unsupported syntax outside RSTT"
        where
          narrow c = case positionOfRaw t of
            Just pos -> c { ctxLocation = atPosition pos <$> ctxLocation c }
            Nothing -> c
          children = sequence_ (bifoldMap (\(ScopedAST _ b) -> [visit b]) ((:[]) . visit) sig)
          interval = report RSTTIntervalWarning "Auxiliary interval or involution outside RSTT"
          modal = report RSTTModalWarning "Modal syntax outside RSTT"
  when (inspection (ctxSafeMode ctx) == Current) (visit term)

-- | Visit concrete alternatives of a neutral under their guards. The
-- declaration or binder checks the abstract contract separately.
branches :: Distinct n => Value n -> (Value n -> Check n ()) -> Check n ()
branches ty visit = do
  _ <- spine Kind ty $ \origin result _ -> do
    case origin of
      Parameter -> pure ()
      Reduced -> visit result
    pure ObjectType
  pure ()
