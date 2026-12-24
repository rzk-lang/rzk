{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

module Rzk.Main where

import           Control.Exception    (displayException)
import           Control.Monad        (forM, when)
import           Control.Monad.Except (ExceptT (..), runExceptT,
                                       throwError, withExceptT)
import           Control.Monad.IO.Class (liftIO)
import           Data.Bifunctor       (first)
import qualified Data.ByteString      as BS
import           Data.List            (sort)
import           Data.Maybe           (fromMaybe)
import qualified Data.Text            as T
import qualified Data.Text.IO         as T
import qualified Data.Yaml            as Yaml
import           System.Directory     (doesPathExist)
import           System.Exit          (die)
import           System.FilePath      (isAbsolute, takeDirectory)
import           System.FilePath.Glob (compile, glob, globDir1)
import           System.IO            (hPutStrLn, stderr)
import           System.IO.Error      (ioeSetFileName, tryIOError)

import qualified Language.Rzk.Syntax  as Rzk
import           Rzk.Diagnostic       (Diagnostic (..), diagnoseInputError, diagnoseParseError)
import           Rzk.Parse            (parseModuleWithDiagnostics, parseWithDiagnostics)
import           Rzk.Project.Config
import           Rzk.TypeCheck

-- | A source rejected before typechecking.
data ParseError
  = ParseError FilePath String
  | InputError FilePath String
  deriving (Eq, Show)

parseInput :: FilePath -> IO T.Text -> ExceptT ParseError IO Rzk.Module
parseInput path readSource = do
  source <- readInput path readSource
  parseSource path source

parseSource :: FilePath -> T.Text -> ExceptT ParseError IO Rzk.Module
parseSource path = withExceptT fst . parseSourceWithDiagnostic path

parseSourceWithDiagnostic :: FilePath -> T.Text -> ExceptT (ParseError, Diagnostic) IO Rzk.Module
parseSourceWithDiagnostic path source =
  withExceptT failure (ExceptT (parseWithDiagnostics path source))
  where
    failure d = (ParseError path (diagnosticMessage d), d)

reportParseError :: ParseError -> IO a
reportParseError (InputError _ message) = die message
reportParseError (ParseError path message) =
  die ("An error occurred when parsing " <> source <> "\n" <> message)
  where
    source = if path == "<stdin>" then "stdin" else "file " <> path

parseStdin :: IO Rzk.Module
parseStdin = runInput (parseInput "<stdin>" T.getContents)

runInput :: ExceptT ParseError IO a -> IO a
runInput action = runExceptT action >>= either reportParseError pure

readInput :: FilePath -> IO a -> ExceptT ParseError IO a
readInput path action = liftIO (tryIOError action) >>= \case
  Left err -> throwError (InputError path (displayException (ioeSetFileName err path)))
  Right x -> pure x

-- | Expand one pattern, reporting the project file when it supplied the glob.
expandPattern :: Maybe FilePath -> FilePath -> ExceptT ParseError IO [FilePath]
expandPattern project patternPath = readInput patternPath matches >>= \case
  [] -> do
    let message = "No files match '" <> patternPath <> "'"
        prefix = maybe "" (<> ": ") project
    throwError (InputError (fromMaybe patternPath project) (prefix <> message))
  paths -> pure (sort paths)
  where
    -- The directory itself may contain glob metacharacters.
    matches = case takeDirectory <$> project of
      Just dir | dir /= "." && not (isAbsolute patternPath) -> globDir1 (compile patternPath) dir
      _ -> glob patternPath

globNonEmpty :: FilePath -> IO [FilePath]
globNonEmpty = runInput . expandPattern Nothing

readProject :: FilePath -> ExceptT ParseError IO [FilePath]
readProject path = do
  contents <- readInput path (BS.readFile path)
  case Yaml.decodeEither' @ProjectConfig contents of
    Left err -> throwError (InputError path
      (path <> ": Invalid project configuration\n" <> Yaml.prettyPrintParseException err))
    Right config -> pure (include config)

extractFilesFromRzkYaml :: FilePath -> IO [FilePath]
extractFilesFromRzkYaml = runInput . readProject

-- | With no file patterns, look for rzk.yaml before falling back to stdin.
data InputSpec = FilePatterns [FilePath] | ProjectFile FilePath
  deriving (Eq, Show)

defaultProject :: FilePath
defaultProject = "rzk.yaml"

resolvePaths :: [FilePath] -> ExceptT ParseError IO (Maybe [FilePath])
resolvePaths = resolveInput . FilePatterns

resolveInput :: InputSpec -> ExceptT ParseError IO (Maybe [FilePath])
resolveInput (FilePatterns []) = do
  exists <- readInput defaultProject (doesPathExist defaultProject)
  if exists then resolveInput (ProjectFile defaultProject) else pure Nothing
resolveInput (FilePatterns paths) = Just . concat <$> mapM (expandPattern Nothing) paths
resolveInput (ProjectFile path) = do
  patterns <- readProject path
  when (null patterns) $
    throwError (InputError path (path <> ": Expected at least one path in 'include'"))
  Just . concat <$> mapM (expandPattern (Just path)) patterns

-- | Formatting requires file paths, either explicit or from the project.
expandRzkPathsOrYaml :: [FilePath] -> IO [FilePath]
expandRzkPathsOrYaml = expandInputFiles . FilePatterns

expandInputFiles :: InputSpec -> IO [FilePath]
expandInputFiles input = runInput (resolveInput input) >>= \case
  Nothing -> die "No paths given and no rzk.yaml found"
  Just files -> pure files

parseRzkFilesOrStdin :: [FilePath] -> IO [(FilePath, Rzk.Module)]
parseRzkFilesOrStdin = runInput . parseInputs

-- | Stop at the first parse error, retaining the file name for diagnostics.
parseInputs :: [FilePath] -> ExceptT ParseError IO [(FilePath, Rzk.Module)]
parseInputs paths = map (fmap snd) <$> parseInputsWithSource paths

-- | Keep the exact input available for diagnostic edits, including stdin.
parseInputsWithSource :: [FilePath] -> ExceptT ParseError IO [(FilePath, (T.Text, Rzk.Module))]
parseInputsWithSource = withExceptT fst . parseInputsWithDiagnostics

-- | Keep the CLI error alongside its structured diagnostic so that neither
-- output format needs to recover information from the other.
parseInputsWithDiagnostics
  :: [FilePath] -> ExceptT (ParseError, Diagnostic) IO [(FilePath, (T.Text, Rzk.Module))]
parseInputsWithDiagnostics = parseInputSpec . FilePatterns

parseInputSpec
  :: InputSpec -> ExceptT (ParseError, Diagnostic) IO [(FilePath, (T.Text, Rzk.Module))]
parseInputSpec input = withExceptT inputDiagnostic (resolveInput input) >>= \case
  Nothing -> (: []) <$> load "<stdin>" T.getContents
  Just files -> do
    case input of
      ProjectFile path -> reportProject path
      FilePatterns [] -> reportProject defaultProject
      FilePatterns _ -> pure ()
    forM files $ \path -> do
      liftIO $ hPutStrLn stderr ("Loading file " <> path)
      load path (T.readFile path)
  where
    reportProject path = liftIO $ hPutStrLn stderr ("Using Rzk project structure specified in " <> path)
    inputDiagnostic e@(InputError path msg) = (e, diagnoseInputError path msg)
    inputDiagnostic e@(ParseError path msg) = (e, diagnoseParseError path msg)
    load path readSource = do
      src <- withExceptT inputDiagnostic (readInput path readSource)
      rzkModule <- parseSourceWithDiagnostic path src
      pure (path, (src, rzkModule))

-- | Check a module using the classic checker. Use 'typecheckStringSafe'
-- to handle unmatched closing delimiters as well.
typecheckString :: T.Text -> Either T.Text T.Text
typecheckString = typecheckParsed . parseModuleWithDiagnostics "<stdin>"

-- | Check Playground input, returning layout errors as diagnostics.
typecheckStringSafe :: T.Text -> IO (Either T.Text T.Text)
typecheckStringSafe source = typecheckParsed <$> parseWithDiagnostics "<stdin>" source

typecheckParsed :: Either Diagnostic Rzk.Module -> Either T.Text T.Text
typecheckParsed parsed = do
  rzkModule <- first (T.pack . diagnosticMessage) parsed
  case typecheckModules [("<stdin>", rzkModule)] of
    Left err -> Left $ T.unlines
      [ "An error occurred when typechecking!"
      , "Rendering type error... (this may take a few seconds)"
      , T.unlines
        [ "Type Error:"
        , T.pack $ ppTypeErrorInScopedContext BottomUp err
        ]
      ]
    Right _ -> pure "Everything is ok!"
