{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
-- | Positions and schematic prefixes in NbE elaboration. The two
-- saturation rules follow "Rzk.TypeCheck.MetaPrefix". Compute arities
-- from the current telescope, including any section parameters.
--
-- A shape must remain independent of ambient points after substitution.
-- When support reaches an ordinary parameter, record its position. An
-- application checks that actual with no ambient points allowed. This
-- can impose the same requirement on a parameter of the caller. A
-- leading alias renumbers outstanding positions, and closing a section
-- turns each captured assumption into an explicit argument.
module Rzk.Check.Fragment
  ( at, declaration, parameter, outside, function, actual, variable, binder, meta, arity
  , applied, typeValue
  , exportType, checkLambda, elaborated, binderType, codomain, shapeArgument, base, checkType ) where

import Control.Monad (forM_, when)
import Data.Bifoldable (bifoldMap)
import Data.Maybe (isJust)
import Data.Monoid (All (..))
import Control.Monad.Foil (Distinct)
import qualified Control.Monad.Foil as Foil
import Control.Monad.Free.Foil (AST (..), ScopedAST (..))
import qualified FreeFoil.NbE as NbE
import Rzk.Check.Context
import Rzk.Check.Error
import Rzk.Check.Monad
import Rzk.Check.Safe (locally, report, inspect, fresh, branches, signature, uniform)
import Rzk.Check.Topes (emptyTopeContext)
import Rzk.Check.Syntax
import Rzk.Check.Value

at :: Position -> Prefix -> Check n a -> Check n a
at pos permission = locally $ \c -> c
  { safePosition = pos, safePrefix = permission, supplied = 0, nextParameter = Nothing }

-- The statement and its proof number the same telescope independently.
-- All names of a destructuring pattern belong to one argument.
declaration :: Position -> Check n a -> Check n a
declaration pos = at pos Allowed . locally (\c -> c { nextParameter = Just 1 })

parameter :: (Distinct n, Distinct l) => Pattern n l -> Check l a -> Check l a
parameter pat = bindParameters (map snd (patternNames pat))

-- A Π returned as type-valued data introduces no argument of the
-- declaration. We cannot defer a demand on its binder to a later call.
typeValue :: Check n a -> Check n a
typeValue = locally $ \c -> case safePosition c of
  TypeData -> c { nextParameter = Nothing }
  _ -> c

bindParameters :: [Foil.Name n] -> Check n a -> Check n a
bindParameters names = locally $ \c -> case nextParameter c of
  Nothing -> c
  Just i -> c
    { nextParameter = Just (i + 1)
    , shapeParameters = [(x, ArgumentAt i) | x <- names] <> shapeParameters c
    }

outside :: Check n a -> Check n a
outside = at TypeData Outside

sensitivity :: Options -> MetaPrefixSensitivity
sensitivity opts
  | safeEnabled opts = MetaPrefixStrict
  | otherwise = optMetaPrefix opts

-- | Carry the number of eliminations down to the original variable,
-- stopping at any other head. The variable is visited exactly once.
function :: Raw n -> Check n a -> Check n a
function f = case f of
  Var{} -> more
  RApp{} -> more
  _ -> outside
  where more = locally $ \c -> c { supplied = supplied c + 1 }

meta :: Distinct n => Value n -> Check n Bool
meta ty = do
  inspectionStep
  case force (stripRestrictions ty) of
    VUniverse -> pure True
    VUniverseCube -> pure True
    VUniverseTope -> pure True
    VTypeShape{} -> pure True
    VAnn{} -> uniform False (stripRestrictions ty) meta
    VTypeFun env md a shape b -> do
      schematic <- meta a
      if schematic then pure True else do
        s <- askScope
        c <- askContext
        underFreshVar s c md a shape $ \s' c' x ->
          inContext (ContextWithScope s' c') $
            meta (codomainAt s' c' (Foil.sink env) b (NbE.vvar x))
    _ -> pure False

arity :: Distinct n => Value n -> Check n Int
arity ty = do
  inspectionStep
  case piOf ty of
    Nothing | VAnn{} <- force (stripRestrictions ty) -> uniform 0 (stripRestrictions ty) arity
            | otherwise -> pure 0
    Just (Pi env md a shape b) -> do
      s <- askScope
      c <- askContext
      rest <- underFreshVar s c md a shape $ \s' c' x ->
        inContext (ContextWithScope s' c') $
          arity (codomainAt s' c' (Foil.sink env) b (NbE.vvar x))
      if rest > 0 then pure (rest + 1) else fromEnum <$> meta a

shapeChecks :: Distinct n => Check n () -> Check n ()
shapeChecks action = do
  opts <- asksContext ctxOptions
  phase <- asksContext (inspection . ctxSafeMode)
  when (phase == Current && (safeEnabled opts || optWarnShapeDependency opts)) (inspect action)

-- Preserve obligations through a leading alias or partial application.
-- A function passed as data has no place to carry a stronger contract.
variable :: Distinct n => Entry n -> Check n ()
variable e = do
  policy <- asksContext (sensitivity . ctxOptions)
  pos <- asksContext ctxSafeMode
  shapeChecks $ case entryShapeInputs e of
    Nothing -> do
      -- Propagate uncertainty without repeating an advisory at every use.
      -- A later strict caller must still fail, even through a chain of aliases.
      unknownShapeInputs
      mode <- asksContext (safeMode . ctxOptions)
      let old = entryOptions e
      when (mode == RSTTSafeError || not (safeEnabled old || optWarnShapeDependency old)) $
        failWith (TypeErrorOther "Unknown shape requirements of a dependency")
    Just inputs -> forM_ inputs $ \slot -> case slot of
      SectionAt _ -> requireIndependent slot
      ArgumentAt i | i <= supplied pos -> pure ()
                   | Just j <- nextParameter pos, safePosition pos == TypeData ->
                       requireIndependent (ArgumentAt (j + i - supplied pos - 1))
                   | otherwise -> failWith (TypeErrorOther "A function with shape requirements escapes its telescope")
  when (policy /= MetaPrefixOff && entryKind e == EntryTopLevel && safePrefix pos /= Allowed) $
    inspect $ do
      required <- arity (entryType e)
      let count = supplied pos
          msg = maybe "A declaration" show (entryName e) <> " requires " <> show required
            <> " arguments through its last schematic parameter, got " <> show count
      when (count < required) $ case safePrefix pos of
        Outside -> report MetaPrefixWarning msg
        StructuralOnly | policy == MetaPrefixStrict -> report MetaPrefixWarningStrictOnly msg
        _ -> pure ()

binder :: Distinct n => Value n -> Check n ()
binder ty = do
  opts <- asksContext ctxOptions
  permission <- asksContext (safePrefix . ctxSafeMode)
  when (permission == Outside && (safeEnabled opts || optWarnMetaBinder opts)) $
    inspect $ do
      schematic <- meta ty
      when schematic (report MetaBinderWarning "A schematic binder occurs inside a term")

-- The head is retained in the elaborated application, even when
-- evaluation of the result forgets the shape.
applied :: Distinct n => Core n -> Value n -> Check n ()
applied f arg = shapeChecks (go 1 f)
  where
    go i (App g _) = go (i + 1) g
    go i (Var x) = do
      e <- asksContext (lookupEntry x)
      forM_ (entryShapeInputs e) $ \inputs ->
        when (ArgumentAt i `elem` inputs) (closed "argument used in a shape" arg)
    go _ _ = pure ()

-- An argument may itself bind schematic parameters. Strict saturation
-- additionally requires a named receiver and a position in its prefix.
actual :: Distinct n => Core n -> Value n -> Check n a -> Check n a
actual f ty action = do
  opts <- asksContext ctxOptions
  let receiver i (App g _) = receiver (i + 1) g
      receiver i (Var x) = do
        e <- asksContext (lookupEntry x)
        if entryKind e == EntryTopLevel then (>= i) <$> arity (entryType e) else pure False
      receiver _ _ = pure False
      permission = do
        schematic <- meta ty
        if not schematic then pure Outside else do
          strict <- receiver 1 f
          pure (if strict then Allowed else StructuralOnly)
  if sensitivity opts == MetaPrefixOff && not (optWarnMetaBinder opts)
    then outside action
    else attempt permission >>= \case
      Left err@(ErrorInContext _ TypeErrorRSTT{}) -> rethrow err
      Left _ -> report RSTTIncompleteWarning "Cannot determine the schematic prefix" >> outside action
      Right p -> at TypeData p action

-- | A binder type is assumed. The body of a concluded Π stays concluded.
binderType :: Check n a -> Check n a
binderType = at Assumed Allowed

base :: Check n a -> Check n a
base = locally $ \c -> c { safePosition = case safePosition c of
                             Concluded -> Concluded
                             _ -> Assumed }

codomain :: (Distinct n, Distinct l) => Pattern n l -> Check l a -> Check l a
codomain pat = locally $ \c -> c
  { safePosition = if safePosition c == Concluded then Concluded else ShapeCodomain
  , shapePoints = map snd (patternNames pat) }

structural :: Distinct n => Check n () -> Check n ()
structural action = do
  opts <- asksContext ctxOptions
  when (safeEnabled opts || optWarnShapeDependency opts || optWarnFreeStandingRestriction opts)
    (inspect action)

-- Inspect computed types in addition to the written children checked by
-- elaboration. A type-valued argument may be erased by the next reduction.
elaborated :: Distinct n => Core n -> Value n -> Check n ()
elaborated term ty = structural $ do
  scope <- askScope
  ctx <- askContext
  case term of
    Lambda{} -> lambdaShape ty
    TypeFun{} -> lambdaShape (evalCore scope ctx term)
    TypeShape{} -> lambdaShape (evalCore scope ctx term)
    TypeId _ (Just a) _ -> outside (formation (evalCore scope ctx a))
    TypeSigma{} -> pure () -- both components were checked as assumptions
    _ -> case force ty of
      VUniverse -> do
        let value = evalCore scope ctx term
        case force value of
          VTypeSigma{} | plainProducts ctx term -> pure ()
          _ -> typeValue (formation value)
      _ -> pure ()

-- Products, U, Unit, λ and application cannot introduce a restriction
-- or a shape on their own. An abstract parameter at bare U has no faces.
-- Its actuals are checked separately. Follow each transparent name at
-- most once, before expanding a shared Σ tree.
plainProducts :: Distinct n => Context n -> Core n -> Bool
plainProducts ctx term = simple term && go Foil.emptyNameSet (freeNamesOf term)
  where
    simple :: Core l -> Bool
    simple (Var _) = True
    simple Universe = True
    simple TypeUnit = True
    simple (Node node) = case node of
      TypeSigmaF{} -> children
      LambdaF (Just (Param _ Universe Nothing)) _ -> children
      AppF{} -> children
      _ -> False
      where children = getAll (bifoldMap (\(ScopedAST _ b) -> All (simple b)) (All . simple) node)
    go _ [] = True
    go seen (x:xs)
      | Foil.nameSetMember x seen = go seen xs
      | Just body <- entryValueCore entry, simple body =
          go (Foil.nameSetInsert x seen) (freeNamesOf body <> xs)
      | entryKind entry == EntryLocal, Nothing <- entryValue entry
      , VUniverse <- force (entryType entry) = go seen xs
      | otherwise = False
      where entry = lookupEntry x ctx

-- Section abstraction wraps the statement in new binders. Inspect the
-- resulting telescope at its original position and policy.
exportType :: Distinct n => Entry n -> Check n ()
exportType entry = do
  opts <- asksContext ctxOptions
  let pos = if isJust (entryValueCore entry) then Concluded else Assumed
      ty = entryType entry
  when (sensitivity opts /= MetaPrefixOff) (inspect (arity ty >> pure ()))
  structural (declaration pos (formation ty))

checkType :: Distinct n => Value n -> Check n ()
checkType = structural . binderType . formation

formation :: Distinct n => Value n -> Check n ()
formation ty = do
  inspectionStep
  pos <- asksContext (safePosition . ctxSafeMode)
  opts <- asksContext ctxOptions
  case force ty of
    VTypeRestricted a faces -> do
      case pos of
        Concluded -> pure ()
        ShapeCodomain -> forM_ faces (independent "restriction boundary" . fst)
        _ -> when (safeEnabled opts || optWarnFreeStandingRestriction opts) $
               report FreeStandingRestrictionWarning $
                 if pos == TypeData then "A free-standing restriction occurs in type-valued data"
                 else "A free-standing restriction occurs in an assumed type"
      base (formation a)
    VTypeFun env md a shape b -> do
      lambdaShape ty
      binderType (formation a)
      fresh md a shape $ \s c x -> do
        let result = codomainAt s c (Foil.sink env) b x
        case force x of
          NbE.VVar point -> bindParameters [point] $ case (pos, shape) of
            (Concluded, _) -> formation result
            (_, Just _) ->
              locally (\p -> p { safePosition = ShapeCodomain, shapePoints = [point] }) (formation result)
            _ -> base (formation result)
          _ -> failWith (TypeErrorOther "Expected a fresh parameter")
    VTypeShape{} -> lambdaShape ty
    VTypeSigma env md a b -> binderType $ do
      formation a
      fresh md a Nothing $ \s c x -> formation (codomainAt s c (Foil.sink env) b x)
    VTypeId _ (Just a) _ -> binderType (formation a)
    VAnn{} -> do
      when (pos /= TypeData) (signature ty)
      branches ty formation
    _ -> pure ()

-- The inclusion in Riehl and Shulman, Appendix A.2, is formed without
-- ambient cube hypotheses. The guard may overhang its domain: intersecting
-- it with the domain preserves its truth under the binder assumption.
checkLambda :: Distinct n => Value n -> Check n ()
checkLambda = structural . lambdaShape

lambdaShape :: Distinct n => Value n -> Check n ()
lambdaShape ty = do
  opts <- asksContext ctxOptions
  phase <- asksContext (inspection . ctxSafeMode)
  when (phase == Current && (safeEnabled opts || optWarnShapeDependency opts)) $ case force ty of
    VTypeShape _ cube _ -> closed "cube domain" cube
    VTypeFun _ _ cube (Just condition) _ -> do
      closed "cube domain" cube
      -- Only a known schematic family is exempt. An ambiguous tail
      -- still permits the stronger check on the domain itself.
      attempt (meta ty) >>= \case
        Right True -> pure ()
        Left err@(ErrorInContext _ TypeErrorRSTT{}) -> rethrow err
        _ -> closed "shape domain" condition
    _ -> pure ()

-- A shape parameter may be forwarded or consumed inside a proof even
-- when the result type forgets it. Impose the same condition at each use.
shapeArgument :: Distinct n => Value n -> Value n -> Check n ()
shapeArgument ty arg = structural $ locally (\p -> p { shapePoints = [] }) (familyArgument ty arg)

-- Type-valued parameters can expose an assumed restriction at a fresh
-- index, even if the body of the receiving declaration ignores them.
familyArgument :: Distinct n => Value n -> Value n -> Check n ()
familyArgument ty arg = do
  inspectionStep
  case force (stripRestrictions ty) of
    domain | Just what <- independentDomain domain -> independent what arg
    VUniverse -> outside (formation arg)
    VTypeFun env md a shape b -> fresh md a shape $ \s c x ->
      case force x of
        NbE.VVar point -> locally (\p -> p { shapePoints = point : shapePoints p }) $
          familyArgument (codomainAt s c (Foil.sink env) b x) (appValue s c (Foil.sink arg) x)
        _ -> failWith (TypeErrorOther "Expected a fresh parameter")
    _ -> pure ()

closed :: Distinct n => String -> Value n -> Check n ()
closed what = locally (\p -> p { shapePoints = [] }) . independent what

independent :: Distinct n => String -> Value n -> Check n ()
independent what value = do
  opts <- asksContext ctxOptions
  phase <- asksContext (inspection . ctxSafeMode)
  when (phase == Current && (safeEnabled opts || optWarnShapeDependency opts)) $
    localContext (\c -> c { ctxTopes = emptyTopeContext }) (support what value)

-- These three domains require independent actuals at every application
-- (see familyArgument), including applications of a local function.
-- Ordinary parameters need an explicit requirement on their declaration.
independentDomain :: Whnf n -> Maybe String
independentDomain = \case
  VTypeShape{} -> Just "tope family argument"
  VUniverseTope -> Just "tope argument"
  VUniverseCube -> Just "cube argument"
  _ -> Nothing

-- Inspect the support of a value, including the types of its free names.
-- Open closures with the evaluator. The coordinates bound here do not
-- count as ambient points. Do not select different shapes on local faces.
support :: Distinct n => String -> Value n -> Check n ()
support what v = do
  inspectionStep
  s <- askScope
  c <- askContext
  let visit = support what
  case force v of
    NbE.VVar x | x `elem` shapePoints (ctxSafeMode c) -> pure ()
               | otherwise -> do
        let e = lookupEntry x c
        if isCube s c (entryType e) && not (isJust (entryValue e))
          then report RSTTShapeDependencyWarning
                 ("Context-dependent " <> what <> maybe "" ((" at " <>) . show) (entryName e))
          else do
            -- Substitution may introduce an ambient point even when the
            -- parameter's own type is closed. Propagate this demand to
            -- actual arguments, including through forwarding definitions.
            case independentDomain (force (stripRestrictions (entryType e))) of
              Just _ -> pure ()
              Nothing -> case lookup x (shapeParameters (ctxSafeMode c)) of
                Just slot -> requireIndependent slot
                Nothing | entryKind e == EntryLocal ->
                  failWith (TypeErrorOther "Cannot establish shape independence for a local parameter")
                Nothing -> pure ()
            visit (entryType e)
    VAnn term _ -> visit term
    VLambda env (Just (Param md a shape)) body -> do
      visit a
      mapM_ visit shape
      fresh md a Nothing $ \s' c' x -> case force x of
        NbE.VVar point -> locally (\p -> p { shapePoints = point : shapePoints p }) $
          support what (evalScope s' c' (Foil.sink env) body x)
        _ -> failWith (TypeErrorOther "Expected a fresh coordinate")
    VTypeFun env md a shape b -> do
      visit a
      mapM_ visit shape
      fresh md a Nothing $ \s' c' x -> case force x of
        NbE.VVar point -> locally (\p -> p { shapePoints = point : shapePoints p }) $
          support what (codomainAt s' c' (Foil.sink env) b x)
        _ -> failWith (TypeErrorOther "Expected a fresh coordinate")
    VTypeSigma env md a b -> do
      visit a
      fresh md a Nothing $ \s' c' x -> support what (codomainAt s' c' (Foil.sink env) b x)
    NbE.VNode node -> mapM_ visit (bifoldMap (const []) (:[]) node)
    _ -> failWith (TypeErrorOther "Cannot determine shape dependencies")
