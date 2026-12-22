{-# LANGUAGE CPP               #-}
{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

module Main (main) where

#ifndef __GHCJS__
import           Main.Utf8               (withUtf8)
#endif

import           Control.Applicative     ((<|>))
import           Control.Monad           (forM, forM_, unless, when, (>=>))
import           Data.Maybe              (isJust)

#ifdef LSP_ENABLED
import           Data.Functor            (void)
import           Language.Rzk.VSCode.Checker (EditorChecker (..))
import           Language.Rzk.VSCode.Lsp (runLspWithChecker)
#endif

import qualified Options.Applicative     as O
import           Options.Generic
import           System.Exit             (exitFailure, exitSuccess)
import           System.IO               (hPutStrLn, stderr)

import           Data.Aeson              (encode)
import qualified Data.ByteString.Lazy.Char8 as BL8
import           Data.Functor            ((<&>))
import qualified Data.Text.IO            as T

import qualified Language.Rzk.Syntax    as Syntax
import           Rzk.Diagnostic          (Diagnostic (..), Severity (..),
                                          diagnoseCheckWarning, diagnoseHole,
                                          diagnoseTypeError, ppCheckWarning,
                                          ppHoleInfo)
import           Rzk.Format              (formatFile, formatFileWrite,
                                          isWellFormattedFile)
import qualified Rzk.Check               as Check
import           Rzk.Main
import           Rzk.TypeCheck
import           Rzk.TypeCheck.Fragment.RSTT (parseRSTTSafeMode, requestsRSTTChecks)
import           Rzk.Version             (ppVersionInfo, versionInfo,
                                          versionString)

data FormatOptions = FormatOptions
  { check :: Bool
  , write :: Bool
  } deriving (Generic, Show, ParseRecord, Read, ParseField)

instance ParseFields FormatOptions where
  parseFields _ _ _ _ = FormatOptions
    <$> parseFields (Just "Check if the files are correctly formatted") (Just "check") (Just 'c') Nothing
    <*> parseFields (Just "Write formatted file to disk") (Just "write") (Just 'w') Nothing

data TypecheckOptions = TypecheckOptions
  { typecheckAllowHoles :: Bool
  , typecheckJson       :: Bool
  , typecheckRSTTSafe   :: Maybe String
  , typecheckChecker    :: Maybe String
  } deriving (Generic, Show, ParseRecord, Read, ParseField)

instance ParseFields TypecheckOptions where
  parseFields _ _ _ _ = TypecheckOptions
    <$> parseFields (Just "Allow unsolved holes: report each hole's goal and local context instead of failing") (Just "allow-holes") (Just 'H') Nothing
    <*> parseFields (Just "Output diagnostics (type errors and holes) as JSON on stdout") (Just "json") (Just 'j') Nothing
    <*> parseFields (Just "Enforce RSTT fragment checks throughout the run: warn, error, or off") (Just "rstt-safe") Nothing Nothing
    <*> parseFields (Just "The checker to run: classic (the default) or nbe") (Just "checker") Nothing Nothing

data VersionOptions = VersionOptions
  { versionFull :: Bool
  , versionJson :: Bool
  } deriving (Generic, Show, ParseRecord, Read, ParseField)

instance ParseFields VersionOptions where
  parseFields _ _ _ _ = VersionOptions
    <$> parseFields (Just "Print the commit, compiler, platform and LSP support as well") (Just "full") (Just 'f') Nothing
    <*> parseFields (Just "Output the build details as JSON on stdout") (Just "json") (Just 'j') Nothing

newtype LspOptions = LspOptions (Maybe String)
  deriving (Generic, Show, ParseRecord, Read, ParseField)

instance ParseFields LspOptions where
  parseFields _ _ _ _ = LspOptions
    <$> parseFields (Just "The checker to run: classic (the default) or nbe") (Just "checker") Nothing Nothing

data Command
  = Typecheck TypecheckOptions [FilePath]
  | Lsp LspOptions
  | Format FormatOptions [FilePath]
  | Version VersionOptions
  deriving (Generic, Show, ParseRecord)

commandParser :: O.ParserInfo Command
commandParser = O.info (versionFlag <|> parseRecord) (O.fullDesc <> O.header description)
  where
    description = "rzk: an experimental proof assistant for synthetic ∞-categories"
    -- Parse --version as an alternative to the subcommands, with the same
    -- options as version, so it cannot bypass typechecking.
    versionFlag = O.flag' Version (O.long "version" <> O.help "Show version")
      <*> parseFields Nothing Nothing Nothing Nothing

main :: IO ()
main = do
#ifndef __GHCJS__
  withUtf8 $
#endif
    O.customExecParser (O.prefs (O.multiSuffix "...")) commandParser >>= \case
    Typecheck options paths -> do
      nbeRequested <- case typecheckChecker options of
        Just "nbe"     -> pure True
        Just "classic" -> pure False
        Nothing        -> pure False
        _              -> putStrLn "Unknown --checker (use classic or nbe)" >> exitFailure
      when (nbeRequested && typecheckJson options) $ do
        putStrLn "--json is not supported with --checker=nbe"
        exitFailure
      safeOverride <- forM (typecheckRSTTSafe options) $
        maybe (putStrLn "Unknown --rstt-safe mode (use warn, error, or off)" >> exitFailure) pure
          . parseRSTTSafeMode
      modules <- parseRzkFilesOrStdin paths
      let needsClassic = isJust safeOverride || any (requestsRSTTChecks . snd) modules
          allowHolesFlag = typecheckAllowHoles options
      if nbeRequested && not needsClassic
        then typecheckNbE allowHolesFlag modules
        else do
          when nbeRequested $
            hPutStrLn stderr "Using the classic checker for the requested RSTT mode."
          typecheckClassic allowHolesFlag (typecheckJson options) safeOverride modules

#ifdef LSP_ENABLED
    Lsp (LspOptions checker) ->
      case checker of
        Nothing        -> void (runLspWithChecker ClassicChecker)
        Just "classic" -> void (runLspWithChecker ClassicChecker)
        Just "nbe"     -> void (runLspWithChecker NbeChecker)
        _              -> putStrLn "Unknown --checker (use classic or nbe)" >> exitFailure
#else
    Lsp _ -> error "rzk lsp is not supported with this build"
#endif

    Format (FormatOptions {check, write}) paths -> do
      when (check && write) (error "Options --check and --write are mutually exclusive")
      expandedPaths <- expandRzkPathsOrYaml paths
      case expandedPaths of
        [] -> error "No files found"
        filePaths -> do
          when (not check && not write) $ forM_ filePaths (formatFile >=> T.putStrLn)
          when write $ forM_ filePaths formatFileWrite
          when check $ do
            results <- forM filePaths $ \path -> isWellFormattedFile path <&> (path,)
            let notFormatted = map fst $ filter (not . snd) results
            unless (null notFormatted) $ do
              putStrLn "Some files are not well formatted:"
              forM_ notFormatted $ \path -> putStrLn ("  " <> path)
              exitFailure
            exitSuccess

    -- The bare version is the default on purpose: tools (the VS Code
    -- extension among them) run `rzk version` and read stdout as the version
    -- string, so the details go behind a flag.
    Version (VersionOptions {versionFull, versionJson})
      | versionJson -> BL8.putStrLn (encode versionInfo)
      | versionFull -> putStr (ppVersionInfo versionInfo)
      | otherwise   -> putStrLn versionString

typecheckNbE :: Bool -> [(FilePath, Syntax.Module)] -> IO ()
typecheckNbE allowHolesFlag modules = do
  let options = Check.defaultOptions
        { Check.optHoles = if allowHolesFlag then Check.HolesDeferred else Check.HolesAreErrors }
  case Check.checkModules options modules of
    Check.Checked _ctx _decls errors warnings hints holes -> do
      forM_ warnings (putStrLn . Check.ppWarning)
      forM_ hints (putStrLn . Check.ppHint)
      forM_ holes (putStr . Check.ppHoleInfo)
      case errors of
        [] -> putStrLn "Everything is ok!"
        _  -> do
          forM_ errors $ \err -> putStrLn $ unlines
            [ "An error occurred when typechecking!"
            , "Type Error:"
            , Check.ppErrorInContext err ]
          exitFailure

typecheckClassic :: Bool -> Bool -> Maybe RSTTSafeMode -> [(FilePath, Syntax.Module)] -> IO ()
typecheckClassic allowHolesFlag jsonFlag safeOverride modules = do
  let baseContext = if jsonFlag || allowHolesFlag then allowHoles emptyContext else emptyContext
      result = checkedModules modules (baseContext { ctxRSTTSafeOverride = safeOverride })
      reportError err = do
        putStrLn "An error occurred when typechecking!"
        putStrLn $ unlines
          [ "Type Error:"
          , ppTypeErrorInScopedContext BottomUp err
          ]
  if jsonFlag
    -- Machine-readable mode: emit every diagnostic (type errors as errors,
    -- holes as hints) as a JSON array on stdout; progress goes to stderr.
    -- Exit non-zero iff there is an error-severity diagnostic.
    then do
      let diagnostics = case result of
            Left err -> [diagnoseTypeError BottomUp err]
            Right (Checked _ctx _decls errors warnings, holes) ->
              map (diagnoseTypeError BottomUp) errors
                ++ map diagnoseCheckWarning warnings
                ++ map diagnoseHole holes
      BL8.putStrLn (encode diagnostics)
      when (any ((== SeverityError) . diagnosticSeverity) diagnostics) exitFailure
    else if allowHolesFlag
      then case result of
        Left err -> reportError err >> exitFailure
        Right (Checked _ctx _decls errors warnings, holes) -> do
          forM_ warnings (putStrLn . ppCheckWarning)
          forM_ holes (putStr . ppHoleInfo)
          case errors of
            [] -> putStrLn ("Everything is ok! (" <> show (length holes) <> " hole(s))")
            _  -> do forM_ errors reportError; exitFailure
      else case result of
        Left err -> reportError err >> exitFailure
        Right (Checked _ _ errors warnings, _) -> do
          forM_ warnings (putStrLn . ppCheckWarning)
          case errors of
            [] -> putStrLn "Everything is ok!"
            _ -> do forM_ errors reportError; exitFailure
