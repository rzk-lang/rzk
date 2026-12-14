{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
-- | Positions and schematic prefixes in NbE elaboration. The two
-- saturation rules follow "Rzk.TypeCheck.MetaPrefix". Compute arities
-- from the current telescope, including any section parameters.
module Rzk.Check.Fragment
  ( at, outside, function, actual, variable, binder, meta, arity ) where

import Control.Monad (when)
import Control.Monad.Foil (Distinct)
import qualified Control.Monad.Foil as Foil
import Control.Monad.Free.Foil (AST (..))
import qualified FreeFoil.NbE as NbE
import Rzk.Check.Context
import Rzk.Check.Error
import Rzk.Check.Monad
import Rzk.Check.Safe (locally, report, inspect)
import Rzk.Check.Syntax
import Rzk.Check.Value

at :: Position -> Prefix -> Check n a -> Check n a
at pos permission = locally $ \c -> c
  { safePosition = pos, safePrefix = permission, supplied = 0 }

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
    VTypeFun env md a shape b -> do
      domain <- meta a
      if domain then pure True else do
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
    Nothing -> pure 0
    Just (Pi env md a shape b) -> do
      s <- askScope
      c <- askContext
      rest <- underFreshVar s c md a shape $ \s' c' x ->
        inContext (ContextWithScope s' c') $
          arity (codomainAt s' c' (Foil.sink env) b (NbE.vvar x))
      if rest > 0 then pure (rest + 1) else fromEnum <$> meta a

variable :: Distinct n => Entry n -> Check n ()
variable e = do
  policy <- asksContext (sensitivity . ctxOptions)
  pos <- asksContext ctxSafeMode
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
binder domain = do
  opts <- asksContext ctxOptions
  permission <- asksContext (safePrefix . ctxSafeMode)
  when (permission == Outside && (safeEnabled opts || optWarnMetaBinder opts)) $
    inspect $ do
      schematic <- meta domain
      when schematic (report MetaBinderWarning "A schematic binder occurs inside a term")

-- An argument may itself bind schematic parameters. Strict saturation
-- additionally requires a named receiver and a position in its prefix.
actual :: Distinct n => Core n -> Value n -> Check n a -> Check n a
actual f domain action = do
  opts <- asksContext ctxOptions
  let receiver i (App g _) = receiver (i + 1) g
      receiver i (Var x) = do
        e <- asksContext (lookupEntry x)
        if entryKind e == EntryTopLevel then (>= i) <$> arity (entryType e) else pure False
      receiver _ _ = pure False
      permission = do
        schematic <- meta domain
        if not schematic then pure Outside else do
          strict <- receiver 1 f
          pure (if strict then Allowed else StructuralOnly)
  if sensitivity opts == MetaPrefixOff && not (optWarnMetaBinder opts)
    then outside action
    else attempt permission >>= \case
      Left _ -> report RSTTIncompleteWarning "Cannot determine the schematic prefix" >> outside action
      Right p -> at TypeData p action
