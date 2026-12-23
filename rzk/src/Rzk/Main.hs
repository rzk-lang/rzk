{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

module Rzk.Main where

import           Control.Exception    (displayException)
import           Control.Monad        (forM, when)
import           Control.Monad.Except (ExceptT (..), runExceptT,
                                       throwError, withExceptT)
import           Control.Monad.IO.Class (liftIO)
import           Data.List            (sort)
import           Data.Maybe           (fromMaybe)
import qualified Data.Text            as T
import qualified Data.Text.IO         as T
import qualified Data.Yaml            as Yaml
import           System.Directory     (doesPathExist)
import           System.Exit          (die)
import           System.FilePath.Glob (glob)
import           System.IO            (hPutStrLn, stderr)
import           System.IO.Error      (ioeSetFileName, tryIOError)

import qualified Language.Rzk.Syntax  as Rzk
import           Rzk.Diagnostic       (Diagnostic (..), diagnoseInputError, diagnoseParseError)
import           Rzk.Parse            (parseWithDiagnostics)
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
expandPattern project patternPath = readInput patternPath (glob patternPath) >>= \case
  [] -> do
    let message = "No files match '" <> patternPath <> "'"
        prefix = maybe "" (<> ": ") project
    throwError (InputError (fromMaybe patternPath project) (prefix <> message))
  paths -> pure (sort paths)

globNonEmpty :: FilePath -> IO [FilePath]
globNonEmpty = runInput . expandPattern Nothing

readProject :: FilePath -> ExceptT ParseError IO [FilePath]
readProject path = readInput path (Yaml.decodeFileEither @ProjectConfig path) >>= \case
  Left err -> throwError (InputError path
    (path <> ": Invalid project configuration\n" <> Yaml.prettyPrintParseException err))
  Right config -> pure (include config)

extractFilesFromRzkYaml :: FilePath -> IO [FilePath]
extractFilesFromRzkYaml = runInput . readProject

-- | Only the absence of both arguments and a project allows stdin.
resolvePaths :: [FilePath] -> ExceptT ParseError IO (Maybe [FilePath])
resolvePaths [] = do
  let path = "rzk.yaml"
  exists <- readInput path (doesPathExist path)
  if not exists then pure Nothing else do
    patterns <- readProject path
    when (null patterns) $
      throwError (InputError path (path <> ": Expected at least one path in 'include'"))
    Just . concat <$> mapM (expandPattern (Just path)) patterns
resolvePaths paths = Just . concat <$> mapM (expandPattern Nothing) paths

-- | Formatting requires file paths, either explicit or from the project.
expandRzkPathsOrYaml :: [FilePath] -> IO [FilePath]
expandRzkPathsOrYaml paths = runInput (resolvePaths paths) >>= \case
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
parseInputsWithDiagnostics paths = withExceptT inputDiagnostic (resolvePaths paths) >>= \case
  Nothing -> (: []) <$> load "<stdin>" T.getContents
  Just files -> do
    when (null paths) $
      liftIO $ hPutStrLn stderr "Using Rzk project structure specified in rzk.yaml"
    forM files $ \path -> do
      liftIO $ hPutStrLn stderr ("Loading file " <> path)
      load path (T.readFile path)
  where
    inputDiagnostic e@(InputError path msg) = (e, diagnoseInputError path msg)
    inputDiagnostic e@(ParseError path msg) = (e, diagnoseParseError path msg)
    load path readSource = do
      src <- withExceptT inputDiagnostic (readInput path readSource)
      rzkModule <- parseSourceWithDiagnostic path src
      pure (path, (src, rzkModule))

typecheckString :: T.Text -> Either T.Text T.Text
typecheckString moduleString = do
  rzkModule <- Rzk.parseModule moduleString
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
