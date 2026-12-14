{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Module checkpoints and the rendered views used by the language server.
-- The NbE path follows the classic server's module-by-module restart model.
module Language.Rzk.VSCode.Checker
  ( EditorChecker (..)
  , CheckerState
  , RzkCachedModule (..)
  , emptyCheckerState
  , checkEditorModule
  , cachedModuleChecker
  , cachedModuleHasErrors
  ) where

import           Data.Maybe               (fromMaybe, isNothing)
import           Language.Rzk.Foil.Names (VarIdent)
import           Language.Rzk.Syntax     (Module)
import qualified Rzk.Check               as NbE
import qualified Rzk.Check.Decl          as NbE
import qualified Rzk.Check.Display       as NbE
import           Rzk.Data.Role            (DataRole (..), DataRoleKind (..))
import           Rzk.Diagnostic
import           Rzk.TypeCheck           (DeclKind (..), DeclView (..), LocationInfo (..),
                                          OutputDirection (TopDown), Rendered (..))
import qualified Rzk.TypeCheck           as Classic
import           Rzk.TypeCheck.BinderTypes (BinderTypeView)
import           Rzk.TypeCheck.Fragment.RSTT (requestsRSTTChecks)

data EditorChecker = ClassicChecker | NbeChecker
  deriving (Eq)

data CheckerState
  = ClassicState Classic.Checked
  | NbeState NbE.Checked

-- | The checkpoint after a module, with its diagnostics and editor views.
data RzkCachedModule = RzkCachedModule
  { cachedModuleChecked     :: CheckerState
  , cachedModuleDecls       :: [DeclView]
  , cachedModuleBinderTypes :: [(VarIdent, BinderTypeView)]
  , cachedModuleDiagnostics :: [Diagnostic]
  , cachedModuleRequestsRSTT :: Bool
  }

emptyCheckerState :: EditorChecker -> CheckerState
emptyCheckerState ClassicChecker = ClassicState Classic.emptyCheckedWithHoles
emptyCheckerState NbeChecker =
  NbeState (NbE.emptyChecked NbE.defaultOptions
    { NbE.optHoles = NbE.HolesDeferred, NbE.optVerbosity = NbE.Silent })

cachedModuleHasErrors :: RzkCachedModule -> Bool
cachedModuleHasErrors = any ((== SeverityError) . diagnosticSeverity) . cachedModuleDiagnostics

cachedModuleChecker :: RzkCachedModule -> EditorChecker
cachedModuleChecker entry = case cachedModuleChecked entry of
  ClassicState _ -> ClassicChecker
  NbeState _     -> NbeChecker

checkEditorModule :: CheckerState -> (FilePath, Module) -> Either Diagnostic RzkCachedModule
checkEditorModule (ClassicState prefix) file@(path, _) =
  case Classic.recheckFrom prefix [file] of
    Left err -> Left (diagnoseTypeError TopDown err)
    Right (checked, holes) -> Right RzkCachedModule
      { cachedModuleChecked = ClassicState checked
      , cachedModuleDecls = fromMaybe [] (lookup path (Classic.declViews checked))
      , cachedModuleBinderTypes = Classic.binderTypesOfFile checked path
      , cachedModuleDiagnostics = map (diagnoseTypeError TopDown) (Classic.checkedErrors checked)
          <> map diagnoseCheckWarning (Classic.checkedWarnings checked)
          <> map diagnoseHole holes
      , cachedModuleRequestsRSTT = requestsRSTTChecks (snd file)
      }
checkEditorModule (NbeState prefix) file =
  case NbE.recheckModule prefix file of
    (checked@(NbE.Checked (NbE.ContextWithScope scope ctx) modules errors warnings hints holes), binders) ->
      let decls = concatMap snd modules
          entry d = NbE.lookupEntry (NbE.declNameOf d) ctx
          formerIds = [ dataRoleDataType role | d <- decls, Just role <- [NbE.entryDataRole (entry d)] ]
          parentName parent = fromMaybe "_" (NbE.entryName (NbE.lookupEntry parent ctx))
          view d =
            let info = entry d
                kind = case NbE.entryDataRole info of
                  Just (DataRole parent _ DataConKind{}) -> DeclKindDataCon (parentName parent)
                  Just (DataRole parent _ DataElimKind{}) -> DeclKindDataElim (parentName parent)
                  Nothing
                    | NbE.declNameOf d `elem` formerIds -> DeclKindData
                    | isNothing (NbE.declValue d) -> DeclKindPostulate
                    | otherwise -> DeclKindDefine
            in DeclView (NbE.declName d) (Rendered (NbE.renderValue scope ctx (NbE.declType d)))
                 (NbE.entryKind info == NbE.EntryAssumption)
                 (convertLocation <$> NbE.declLocation d) kind
      in Right RzkCachedModule
        { cachedModuleChecked = NbeState checked
        , cachedModuleDecls = map view decls
        , cachedModuleBinderTypes = binders
        , cachedModuleDiagnostics =
            [ diagnostic SeverityError (NbE.errorTag e) (NbE.errorLocation e) (NbE.ppErrorInContext e)
            | e <- errors ]
            <> [ diagnostic SeverityWarning (NbE.warningTag w) (NbE.warningLocation w) (NbE.ppWarning w)
               | w <- warnings ]
            <> [ diagnostic SeverityHint (NbE.hintTag h) (NbE.hintLocation h) (NbE.ppHint h) | h <- hints ]
            <> [ diagnostic SeverityWarning "hole" (NbE.holeLocation h) (NbE.ppHoleInfo h) | h <- holes ]
        , cachedModuleRequestsRSTT = requestsRSTTChecks (snd file)
        }
  where
    diagnostic severity code loc message = Diagnostic severity code (convertLocation <$> loc) message Nothing

convertLocation :: NbE.LocationInfo -> LocationInfo
convertLocation (NbE.LocationInfo path line column) = LocationInfo path line column
