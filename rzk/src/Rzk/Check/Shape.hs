{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Cube dependencies of elaborated terms. Following Nikolai Kudasov's
-- checks in "Rzk.TypeCheck.Fragment.RSTT", keep the dependencies of a
-- guard even when evaluating it would discard the guard or its arguments.
-- Abstract closures follow the pattern binders of "Rzk.Check.Value".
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

-- A summary belongs to one environment. The bit answers whether some
-- ambient point occurs, so it contains no names to refresh on scope entry.
data Summary = Summary
  { depends :: Bool
  , mayShape :: Bool
  , form :: Form
  , inferred :: Form
  }

data Form
  = Other
  | Cube
  | Meta
  | Function (Summary -> Summary)
  | Components Summary Summary
  | Pi Summary (Maybe Bool) (Summary -> Summary)
  | Sigma Summary (Summary -> Summary)
  | Carrier Form
  | Restricted Bool Form

type Env n = Foil.Name n -> Summary

unknown :: Summary
unknown = Summary False False Other Other

-- Follow both the declared type and the definition. Only an assumption
-- can introduce a new point.
declaration :: Distinct n => Env n -> Bool -> Core n -> Maybe (Core n) -> Summary
declaration env point ty value =
  let t = analyse env ty
      v = maybe unknown (analyse env) value
  in Summary (point || depends t || depends v) (mayShape v) (form v) (form t)

project :: (Summary -> Summary -> Summary) -> Summary -> Summary
project pick p = case form p of
  Components l r -> pick l r
  _ -> unknown { depends = depends p }

bind :: (Distinct n, Distinct l) => Pattern n l -> Summary -> Env n -> Env l
bind pat arg env = case pat of
  PatternUnit -> env
  PatternPair l r -> case Foil.assertDistinct l of
    Foil.Distinct -> bind r (project (flip const) arg) (bind l (project const arg) env)
  PatternVar{} -> extend
  PatternWildcard{} -> extend
  where extend x = maybe arg env (Foil.unsinkNamePattern pat x)

open :: Distinct n => (forall l. Distinct l => Env l -> Core l -> a)
     -> Env n -> ScopedCore n -> Summary -> a
open k env (ScopedAST pat body) arg = case Foil.assertDistinct pat of
  Foil.Distinct -> k (bind pat arg env) body

parameter :: Bool -> Summary -> Summary
parameter point dom = Summary (point || depends dom) False Other (form dom)

base :: Form -> Form
base (Restricted _ ty) = base ty
base ty = ty

-- A substitution can introduce a shaped Π only through the syntax or
-- one of its free names. Cache this upper bound before unfolding a shared
-- type such as d30 in happy-glued-equal-names-after-unfolding.
possible :: Distinct n => Env n -> Core n -> Bool
possible env t = case t of
  Var x -> mayShape (env x)
  TypeFun _ _ (Just _) _ -> True
  Node sig -> M.getAny (bifoldMap (M.Any . scoped) (M.Any . possible env) sig)
  where
    scoped b = open possible env b unknown

-- The two observations are lazy. For a face we need only the free
-- occurrences, whereas exposing a type may require substitution.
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

local :: Distinct n => Env n -> Maybe (Core n) -> Core n -> Summary
local env Nothing v = analyse env v
local env (Just a) v = declaration env False a (Just v)

schematic :: Form -> Bool
schematic ty = case base ty of
  Meta -> True
  Pi a _ b -> schematic (form a) || schematic (form (b unknown))
  _ -> False

isCubeDomain :: Form -> Bool
isCubeDomain Cube = True
isCubeDomain _ = False

data Position = Assumed | Concluded | Term deriving Eq

data Finding = Capture String | Incomplete

-- Count visited heads across both branches. A bound on depth alone
-- still allows exponential unfolding of repeated applications.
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

-- Inspect the direct boundary with the new point excluded. In a nested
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

-- Inspect written subterms too. In particular a discarded argument is
-- invisible in the computed head. At applications inspect the domain
-- after substituting all the preceding arguments.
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

foldMapFirst :: Foldable f => (a -> Maybe Finding) -> f a -> Maybe Finding
foldMapFirst f = M.getFirst . foldMap (M.First . f)
