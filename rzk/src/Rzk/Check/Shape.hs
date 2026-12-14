{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Check whether a shape depends on an outer cube point. We inspect
-- both the elaborated term and the types exposed by substitution.
-- In particular, a guard can mention a point even when it reduces to
-- bottom and evaluation drops the whole face.
module Rzk.Check.Shape
  ( Summary, unknown, declaration, Position (..), Finding (..), dependency ) where

import Control.Applicative ((<|>))
import Control.Monad.Foil (Distinct)
import qualified Control.Monad.Foil as Foil
import Control.Monad.Free.Foil (AST (..), ScopedAST (..))
import Data.Bifoldable (bifoldMap)
import Data.Maybe (isJust)
import qualified Data.Monoid as M
import Rzk.Check.Syntax

-- | Lazy observations of a term in a given environment. The dependency
-- test only needs to know whether some outer point occurs, so we need
-- no names to refresh when entering a scope.
data Summary = Summary
  { depends :: Bool
    -- ^ Does the term mention an ambient cube point, possibly through
    -- the type or definition of a free variable?
  , mayShape :: Bool
    -- ^ Can the syntax or a free name introduce a shaped Π?
    -- This lets us skip shared Σ-types that contain no shapes.
  , form :: Form
    -- ^ The head of the term after abstract evaluation.
  , inferred :: Form
    -- ^ The head of its type, used to inspect later argument domains
    -- after substituting earlier arguments.
  }

-- | The part of a head needed for shape checks. A closure takes the
-- summary of the argument and analyses the body in the extended environment.
data Form
  = Other
    -- ^ A head the analysis does not distinguish or could not expose.
  | Cube
    -- ^ A cube that can serve as the domain of a shape.
  | Meta
    -- ^ A universe or the type of a tope family.
  | Function (Summary -> Summary)
    -- ^ A λ-abstraction, represented by its body closure.
  | Components Summary Summary
    -- ^ A pair whose components can be inspected separately by projection.
  | Pi Summary (Maybe Bool) (Summary -> Summary)
    -- ^ Domain, shape information, and codomain closure. 'Nothing'
    -- denotes an ordinary binder. For a shaped binder, the Boolean
    -- records whether the shape mentions an ambient point.
  | Sigma Summary (Summary -> Summary)
    -- ^ Type of the first component and the type of the second as a
    -- function of the first.
  | Carrier Form
    -- ^ The carrier of an identity type, checked as an assumption.
  | Restricted Bool Form
    -- ^ Whether any face guard mentions an ambient point, and the
    -- underlying type. Boundary values may depend on outer points.

-- | Summaries of the names in scope, including substituted arguments.
type Env n = Foil.Name n -> Summary

-- | A placeholder with no known dependencies or head information.
-- Use it for the bound point when checking its own boundary.
unknown :: Summary
unknown = Summary False False Other Other

-- | Summarise a declaration from its type and optional body. The flag
-- says whether the declaration itself introduces a cube point.
declaration :: Distinct n => Env n -> Bool -> Core n -> Maybe (Core n) -> Summary
declaration env point ty value =
  let t = analyse env ty
      v = maybe unknown (analyse env) value
  in Summary (point || depends t || depends v) (mayShape v) (form v) (form t)

-- | Select a component of a known pair. For a neutral pair, either
-- projection inherits the dependencies of the whole pair.
project :: (Summary -> Summary -> Summary) -> Summary -> Summary
project pick p = case form p of
  Components l r -> pick l r
  _ -> unknown { depends = depends p }

-- | Extend the environment by matching a pattern against an argument.
-- A pair pattern binds each component to its own projection.
bind :: (Distinct n, Distinct l) => Pattern n l -> Summary -> Env n -> Env l
bind pat arg env = case pat of
  PatternUnit -> env
  PatternPair l r -> case Foil.assertDistinct l of
    Foil.Distinct -> bind r (project (flip const) arg) (bind l (project const arg) env)
  PatternVar{} -> extend
  PatternWildcard{} -> extend
  where extend x = maybe arg env (Foil.unsinkNamePattern pat x)

-- | Run an analysis under a binder with the supplied argument summary.
open :: Distinct n => (forall l. Distinct l => Env l -> Core l -> a)
     -> Env n -> ScopedCore n -> Summary -> a
open k env (ScopedAST pat body) arg = case Foil.assertDistinct pat of
  Foil.Distinct -> k (bind pat arg env) body

-- | A formal parameter inherits dependencies from its domain. Set the
-- flag when the parameter counts as an outer point in the body.
parameter :: Bool -> Summary -> Summary
parameter point dom = Summary (point || depends dom) False Other (form dom)

-- | Look through restrictions when classifying a type by its head.
base :: Form -> Form
base (Restricted _ ty) = base ty
base ty = ty

-- | Look for a shaped Π without unfolding definitions. Each free name
-- contributes its cached answer. Following both components of every
-- shared Σ-type can otherwise take exponential time.
possible :: Distinct n => Env n -> Core n -> Bool
possible env t = case t of
  Var x -> mayShape (env x)
  TypeFun _ _ (Just _) _ -> True
  Node sig -> M.getAny (bifoldMap (M.Any . scoped) (M.Any . possible env) sig)
  where
    scoped b = open possible env b unknown

-- | Keep free occurrences before reduction. For example, a guard
-- @let u := s in BOT@ depends on @s@ even though its head is constant.
-- Only the head observations need to evaluate applications.
analyse :: Distinct n => Env n -> Core n -> Summary
analyse env t = case t of
  Var x -> env x
  _ -> Summary (any (depends . env) (freeNamesOf t)) (possible env t) result ty
  where
    ev = analyse env
    (result, ty) = case t of
      Universe -> (Meta, Other)
      UniverseCube -> (Meta, Other)
      UniverseTope -> (Meta, Other)
      TypeShape{} -> (Meta, Meta)
      TypeUnit -> (Other, Meta)
      TypeSigma _ a b
        | possible env t -> (Sigma (ev a) (open analyse env b), Meta)
        | otherwise -> (Other, Meta)
      TypeId _ a _ -> (Carrier (maybe Other (form . ev) a), Meta)
      TopeTop -> (Other, Meta)
      TopeBottom -> (Other, Meta)
      TopeEQ{} -> (Other, Meta)
      TopeLEQ{} -> (Other, Meta)
      TopeAnd{} -> (Other, Meta)
      TopeOr{} -> (Other, Meta)
      Cube2 -> (Cube, Meta)
      CubeI -> (Cube, Meta)
      CubeUnit -> (Cube, Meta)
      CubeProduct{} -> (Cube, Meta)
      TypeFun _ a shape b -> (Pi (ev a) (depends . ev <$> shape) (open analyse env b), Meta)
      TypeRestricted a rs -> (Restricted (any (depends . ev . fst) rs) (form (ev a)), Meta)
      Lambda param b ->
        let run = open analyse env b
            dom = maybe unknown (ev . paramDomain) param
            shape = depends . ev <$> (param >>= paramShape)
        in (Function run, Pi dom shape (\x -> unknown { form = inferred (run x) }))
      App f x ->
        let fun = ev f
            arg = ev x
        in (case form fun of
              Function run -> form (run arg)
              _ -> Other
           ,case base (inferred fun) of
              Pi _ _ ret -> form (ret arg)
              _ -> Other)
      Pair l r -> (Components (ev l) (ev r), Other)
      First p -> both (project const (ev p))
      Second p -> both (project (flip const) (ev p))
      Let ann v b -> both (open analyse env b (local env ann v))
      TypeAsc v a -> (form (ev v), form (ev a))
      Ann v a -> (form (ev v), form (ev a))
      _ -> (Other, Other)
    both v = (form v, inferred v)

-- | Use the let annotation when present. Its dependencies can differ
-- from those of the inferred type.
local :: Distinct n => Env n -> Maybe (Core n) -> Core n -> Summary
local env Nothing v = analyse env v
local env (Just a) v = declaration env False a (Just v)

-- | A Π is schematic if it quantifies over or into a schematic type.
-- Such a family may relate points from different cube contexts.
schematic :: Form -> Bool
schematic ty = case base ty of
  Meta -> True
  Pi a _ b -> schematic (form a) || schematic (form (b unknown))
  _ -> False

-- | Recognise a cube even when the binder has no explicit shape.
isCubeDomain :: Form -> Bool
isCubeDomain Cube = True
isCubeDomain _ = False

-- | The use of a term determines which boundaries must be independent.
data Position
  = Assumed
    -- ^ An assumed type, such as a function domain or an identity carrier.
  | Concluded
    -- ^ The result of a definition or a type ascription. Restrictions
    -- along its codomain spine may mention outer points.
  | Term
    -- ^ A term, including a type passed as data.
  deriving Eq

-- | The first problem encountered by the shape check.
data Finding
  = Capture String
    -- ^ An outer point occurs in the named part of the shape, e.g.
    -- the cube domain or a restriction boundary.
  | Incomplete
    -- ^ The traversal exhausted its budget before reaching a conclusion.

-- | Check a type exposed by substitution. Each traversal has a budget
-- of 4096 heads shared by both branches of a Π or Σ. Bounding depth
-- alone would still allow exponential expansion.
computed :: Position -> Form -> Maybe Finding
computed pos ty = either Just (const Nothing) (visit 4096 pos ty)
  where
    visit :: Int -> Position -> Form -> Either Finding Int
    visit 0 _ _ = Left Incomplete
    visit fuel position headTy = case base headTy of
      piTy@(Pi a shape b) -> case immediate position piTy of
        Just problem -> Left problem
        Nothing -> do
          left <- visit (fuel - 1) Assumed (form a)
          visit left position (form (b (parameter (isJust shape) a)))
      Sigma a b -> do
        left <- visit (fuel - 1) Assumed (form a)
        visit left Assumed (form (b (parameter False a)))
      Carrier a -> visit (fuel - 1) Assumed a
      _ -> Right (fuel - 1)

-- | Inspect the direct boundary with the new point excluded. In a nested
-- shape the same point belongs to the ambient context.
immediate :: Position -> Form -> Maybe Finding
immediate pos ty = case ty of
  piTy@(Pi a shape b) ->
    let point = isJust shape || isCubeDomain (form a)
        boundary = case form (b unknown) of
          Restricted captured _ -> captured
          _ -> False
        here
          | not point = Nothing
          | depends a = Just (Capture "cube domain")
          | shape == Just True && not (schematic piTy) = Just (Capture "shape domain")
          | pos /= Concluded && boundary && not (schematic piTy) = Just (Capture "restriction boundary")
          | otherwise = Nothing
    in here
  _ -> Nothing

-- | Find the first capture or exhausted traversal in an elaborated term.
-- Inspect written subterms even if reduction discards them. At each
-- application, also check the domain instantiated by preceding arguments.
-- 'Nothing' means that the analysis found no violation. Some heads
-- remain opaque to abstract evaluation.
dependency :: forall n. Distinct n => Position -> Env n -> Core n -> Maybe Finding
dependency pos env t = case t of
  Var{} -> atType
  TypeFun _ a shape b ->
    immediate pos (form (ev t)) <|> go Assumed a <|> foldMapFirst (go Term) shape
      <|> open (dependency pos) env b (parameter (isJust shape) (ev a))
  Lambda param b ->
    let dom = maybe unknown (ev . paramDomain) param
        point = isJust (param >>= paramShape)
    in immediate Concluded (inferred (ev t))
        <|> foldMapFirst (go Assumed . paramDomain) param
        <|> open (dependency Term) env b (parameter point dom)
  TypeSigma _ a b -> go Assumed a <|> open (dependency Assumed) env b (parameter False (ev a))
  TypeRestricted a rs -> go pos a <|> foldMapFirst (\(f,v) -> go Term f <|> go Term v) rs
  Let ann v b -> foldMapFirst (go Concluded) ann <|> go Term v
        <|> open (dependency pos) env b (local env ann v)
  App{} -> spine t [] <|> atType
  TypeAsc v a -> go pos v <|> go Concluded a
  Ann v _ -> go pos v
  Node sig -> atType <|> M.getFirst (bifoldMap (M.First . scoped) (M.First . go Term) sig)
  where
    ev = analyse env
    inspect = computed pos (form (ev t))
    atType = if pos == Term then Nothing else inspect
    go position = dependency position env
    scoped b = open (dependency Term) env b unknown

    -- Share each instantiated codomain with the next argument.
    spine (App f x) xs = spine f (x : xs)
    spine f xs = go Term f <|> arguments (inferred (ev f)) xs
    arguments ty [] = case base ty of
      Meta | pos == Term -> inspect
      _ -> Nothing
    arguments ty (x : xs) =
      let (domain, rest) = case base ty of
            Pi a _ ret -> (computed Assumed (form a), form (ret (ev x)))
            _ -> (Nothing, Other)
      in domain <|> go Term x <|> arguments rest xs

-- | Stop at the first finding in traversal order.
foldMapFirst :: Foldable f => (a -> Maybe Finding) -> f a -> Maybe Finding
foldMapFirst f = M.getFirst . foldMap (M.First . f)
