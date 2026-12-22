{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TypeApplications  #-}

module Rzk.Main where

import           Control.Exception    (ErrorCall (..), catchJust, evaluate)
import           Control.Monad        (forM, when)
import           Control.Monad.Except (ExceptT, runExceptT, throwError)
import           Control.Monad.IO.Class (liftIO)
import           Data.List            (isPrefixOf, sort)
import qualified Data.Text            as T
import qualified Data.Text.IO         as T
import qualified Data.Yaml            as Yaml
import           System.Directory     (doesPathExist)
import           System.Exit          (die)
import           System.FilePath.Glob (glob)
import           System.IO            (hPutStrLn, stderr)

import qualified Language.Rzk.Syntax  as Rzk
import           Rzk.Project.Config
import           Rzk.TypeCheck

-- | A source rejected before typechecking.
data ParseError = ParseError FilePath String
  deriving (Eq, Show)

parseInput :: FilePath -> IO T.Text -> ExceptT ParseError IO Rzk.Module
parseInput path readSource = do
  source <- liftIO readSource
  result <- liftIO $ catchJust layoutError (evaluate (Rzk.parseModule source)) (pure . Left)
  either (throwError . ParseError path . T.unpack) pure result
  where
    -- BNFC's layout resolver throws before Happy can return a parse error.
    -- Only catch layout errors and keep the original message.
    layoutError (ErrorCall msg)
      | "Layout error" `isPrefixOf` msg = Just (T.pack msg)
      | otherwise = Nothing

reportParseError :: ParseError -> IO a
reportParseError (ParseError path message) =
  die ("An error occurred when parsing " <> source <> "\n" <> message)
  where
    source = if path == "<stdin>" then "stdin" else "file " <> path

parseStdin :: IO Rzk.Module
parseStdin = runExceptT (parseInput "<stdin>" T.getContents) >>= either reportParseError pure

-- | Finds matches to the given pattern in the current working directory.
-- **NOTE:** throws exception when 'glob' returns an empty list.
globNonEmpty :: FilePath -> IO [FilePath]
globNonEmpty path = do
  glob path >>= \case
    []    -> error ("File(s) not found at " <> path)
    paths -> return (sort paths)

extractFilesFromRzkYaml :: FilePath -> IO [FilePath]
extractFilesFromRzkYaml rzkYamlPath = do
  eitherConfig <- Yaml.decodeFileEither @ProjectConfig rzkYamlPath
  case eitherConfig of
    Left err -> do
      error ("Invalid or missing rzk.yaml: " ++ Yaml.prettyPrintParseException err)
    Right ProjectConfig{..} -> do
      return include

-- | Given a list of file paths (possibly including globs), expands the globs (if any)
-- or tries to read the list of files from the rzk.yaml file (if no paths are given).
-- Glob patterns in rzk.yaml are also expanded.
expandRzkPathsOrYaml :: [FilePath] -> IO [FilePath]
expandRzkPathsOrYaml = \case
    [] -> do
      let rzkYamlPath = "rzk.yaml"
      rzkYamlExists <- doesPathExist rzkYamlPath
      if rzkYamlExists
        then do
          paths <- extractFilesFromRzkYaml rzkYamlPath
          when (null paths) (error $ "No files found in " <> rzkYamlPath)
          expandRzkPathsOrYaml paths
        else error ("No paths given and no " <> rzkYamlPath <> " found")
    paths -> foldMap globNonEmpty paths

parseRzkFilesOrStdin :: [FilePath] -> IO [(FilePath, Rzk.Module)]
parseRzkFilesOrStdin paths =
  runExceptT (parseInputs paths) >>= either reportParseError pure

-- | Stop at the first parse error, retaining the file name for diagnostics.
parseInputs :: [FilePath] -> ExceptT ParseError IO [(FilePath, Rzk.Module)]
parseInputs = \case
  [] -> do
    let rzkYamlPath = "rzk.yaml"
    rzkYamlExists <- liftIO (doesPathExist rzkYamlPath)
    if rzkYamlExists
      then do
        liftIO $ hPutStrLn stderr ("Using Rzk project stucture specified in " <> rzkYamlPath)
        paths <- liftIO (extractFilesFromRzkYaml rzkYamlPath)
        when (null paths) (error $ "No Rzk files specified in the config file at " <> rzkYamlPath)
        parseInputs paths
      else do
        rzkModule <- parseInput "<stdin>" T.getContents
        pure [("<stdin>", rzkModule)]
  paths -> do
    expandedPaths <- liftIO (foldMap globNonEmpty paths)
    forM expandedPaths $ \path -> do
      liftIO $ hPutStrLn stderr ("Loading file " <> path)
      rzkModule <- parseInput path (T.readFile path)
      pure (path, rzkModule)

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
