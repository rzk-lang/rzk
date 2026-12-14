{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The new checker's entry point: check modules, and report the errors,
-- warnings, hints, and holes with their diagnostics.
module Rzk.Check
  ( Checked (..)
  , checkModules
  , emptyChecked
  , recheckModule
  , module Rzk.Check.Context
  , module Rzk.Check.Error
  ) where

import           Control.Monad.Foil       (Distinct)
import qualified Control.Monad.Foil       as Foil
import           Data.Maybe               (fromMaybe)

import           Language.Rzk.Foil.Names  (VarIdent)
import qualified Language.Rzk.Syntax      as Rzk
import           Rzk.Check.Context
import qualified Rzk.Check.Decl           as Decl
import           Rzk.Check.Decl           (Decl)
import           Rzk.Check.Error
import           Rzk.Check.Monad
import           Rzk.TypeCheck.BinderTypes (BinderTypeView)

-- | What a run produced: the final scope's context, the declarations by
-- file, and the errors, warnings, hints, and holes found.
data Checked where
  Checked
    :: Distinct n
    => ContextWithScope n
    -> [(FilePath, [Decl n])]
    -> [ErrorInContext]
    -> [Warning]
    -> [Hint]
    -> [HoleInfo]
    -> Checked

-- | Check the modules.
checkModules :: Options -> [(FilePath, Rzk.Module)] -> Checked
checkModules options modules = fst (checkFrom False (emptyChecked options) modules)

-- | The checkpoint before the first module.
emptyChecked :: Options -> Checked
emptyChecked options =
  Checked (ContextWithScope Foil.emptyScope (emptyContext { ctxOptions = options })) [] [] [] [] []

-- | Check a module using the scope of the unchanged prefix. The returned
-- declarations and diagnostics belong to this module.
recheckModule :: Checked -> (FilePath, Rzk.Module) -> (Checked, [(VarIdent, BinderTypeView)])
recheckModule prefix file = checkFrom True prefix [file]

checkFrom :: Bool -> Checked -> [(FilePath, Rzk.Module)] -> (Checked, [(VarIdent, BinderTypeView)])
checkFrom collectBinders (Checked prefix _ _ _ _ _) modules =
  let (result, log') = run prefix $ Decl.checkModules modules $ \decls errs -> do
        ctx <- ContextWithScope <$> askScope <*> askContext
        pure (Checked ctx decls errs [] [] [])
      warnings = reverse (logWarnings log')
      hints = reverse (logHints log')
      holes = reverse (logHoles log')
      checked = case result of
        Right (Checked ctx decls errs _ _ _) -> Checked ctx decls errs warnings hints holes
        Left err -> Checked prefix [] [err] warnings hints holes
  in (checked, fromMaybe [] (logBinderTypes log'))
  where
    run = if collectBinders then runCheckWithBinderTypes else runCheck
