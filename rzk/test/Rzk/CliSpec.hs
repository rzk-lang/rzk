{-# LANGUAGE OverloadedStrings #-}

-- | End-to-end tests for the rzk executable.
module Rzk.CliSpec (spec) where

import           Control.Monad              (forM_)
import           Data.Aeson                 (Value (Null), eitherDecodeStrict',
                                             encode, object, withObject, (.:), (.=))
import           Data.Aeson.Types           (parseMaybe)
import qualified Data.ByteString            as BS
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Text                  as T
import qualified Data.Text.Encoding         as T
import           System.Directory           (doesFileExist, makeAbsolute)
import           System.Environment         (getExecutablePath)
import           System.Exit                (ExitCode (..))
import           System.FilePath            (takeDirectory, takeExtension,
                                             (<.>), (</>))
import           System.IO                  (hClose)
import           System.Process             (CreateProcess (..), StdStream (CreatePipe),
                                             proc, readCreateProcessWithExitCode,
                                             readProcessWithExitCode,
                                             waitForProcess, withCreateProcess)
import           Test.Hspec

import           Rzk.Version

-- Cabal puts build tools on PATH. With a targeted Stack test, PATH can
-- still point to an older installation even though Stack built the tool.
rzkExecutable :: IO FilePath
rzkExecutable = do
  testExe <- getExecutablePath
  let buildDir = takeDirectory (takeDirectory testExe)
      local = buildDir </> "rzk" </> "rzk" <.> takeExtension testExe
  built <- doesFileExist local
  pure (if built then local else "rzk")

spec :: Spec
spec = do
  exe <- runIO rzkExecutable

  describe "version CLI" $ do
    let rzk args = readProcessWithExitCode exe args ""
        success output = (ExitSuccess, output ++ "\n", "")

    forM_ ["version", "--version"] $ \command -> do
      it ("prints the bare version for rzk " ++ command) $
        rzk [command] `shouldReturn` success versionString
      forM_ ["--full", "-f"] $ \option ->
        it ("prints build details for rzk " ++ command ++ " " ++ option) $
          rzk [command, option] `shouldReturn` (ExitSuccess, ppVersionInfo versionInfo, "")
      forM_ ["--json", "-j"] $ \option ->
        it ("prints JSON for rzk " ++ command ++ " " ++ option) $
          rzk [command, option] `shouldReturn` success (BL8.unpack (encode versionInfo))

    forM_ [ ["--version", "typecheck"]
          , ["--version", "--json", "typecheck"]
          , ["typecheck", "bad.rzk", "--version"]
          , ["--version", "--checker", "classic"]
          ] $ \args ->
      it ("rejects rzk " ++ unwords args) $ do
        (code, out, err) <- rzk args
        code `shouldNotBe` ExitSuccess
        out `shouldBe` ""
        err `shouldContain` "Usage:"

  describe "input files" $ do
    let run dir args = readCreateProcessWithExitCode
          (proc exe args) { cwd = Just ("test" </> "files" </> dir) } ""
        project = ".." </> "check.yaml"
        unmatched = "unmatched-project" </> "rzk.yaml"
        missing = "missing-*.rzk"
        noMatch = "No files match '" ++ missing ++ "'"
        cases :: [(FilePath, [FilePath], FilePath, String)]
        cases = [ (".", [missing], missing, noMatch)
                , (".", ["--rzk-yaml", unmatched], unmatched, noMatch)
                , (".", ["--rzk-yaml=missing.yaml"], "missing.yaml", "missing.yaml")
                , ("unmatched-project", [], "rzk.yaml", noMatch)
                , ("invalid-project", [], "rzk.yaml", "Invalid project configuration")
                , ("empty-project", [], "rzk.yaml", "Expected at least one path in 'include'")
                ]
    it "resolves globs relative to the selected project instead of the local rzk.yaml" $ do
      (code, out, err) <- run "invalid-project" ["typecheck", "--json", "--rzk-yaml=" ++ project]
      code `shouldBe` ExitSuccess
      out `shouldBe` "[]\n"
      err `shouldContain` ("Using Rzk project structure specified in " ++ project)
      err `shouldContain` "lib.rzk"
      err `shouldContain` "user.rzk"

    it "formats the files from the selected project" $
      run "invalid-project" ["format", "--rzk-yaml", project, "--check"]
        `shouldReturn` (ExitSuccess, "", "")

    forM_ ["typecheck", "format"] $ \command ->
      it ("rejects --rzk-yaml with positional files for " ++ command) $ do
        (code, _, err) <- run "." [command, "--rzk-yaml=check.yaml", "unfinished.rzk"]
        code `shouldBe` ExitFailure 1
        err `shouldContain` "Usage:"

    forM_ cases $ \(dir, paths, file, reason) -> do
      let label = if null paths then dir else unwords paths
      it ("reports " ++ label ++ " as a JSON input error") $ do
        (code, out, err) <- run dir (["typecheck", "--json"] ++ paths)
        code `shouldBe` ExitFailure 1
        err `shouldNotContain` "CallStack"
        case eitherDecodeStrict' (T.encodeUtf8 (T.pack out)) of
          Right [d] | Just message <- parseMaybe (withObject "diagnostic" (.: "message")) d -> do
            message `shouldContain` reason
            d `shouldBe` object
              [ "code" .= ("input-error" :: String)
              , "severity" .= ("error" :: String)
              , "message" .= message
              , "location" .= object ["file" .= file, "line" .= Null, "column" .= Null]
              , "hole" .= Null
              ]
          _ -> expectationFailure out
      forM_ ["typecheck", "format"] $ \command ->
        it ("reports " ++ label ++ " on stderr for " ++ command) $ do
          (code, out, err) <- run dir (command : paths)
          code `shouldBe` ExitFailure 1
          out `shouldBe` ""
          err `shouldContain` file
          err `shouldContain` reason
          err `shouldNotContain` "Usage:"
          err `shouldNotContain` "CallStack"

    it "does not fall back to the local project when the selected file is missing" $ do
      (code, _, err) <- run "invalid-project" ["typecheck", "--rzk-yaml=missing.yaml"]
      code `shouldBe` ExitFailure 1
      err `shouldContain` "missing.yaml"
      err `shouldNotContain` "Invalid project configuration"

    it "requires a file or project for format" $ do
      (code, out, err) <- run "." ["format"]
      code `shouldBe` ExitFailure 1
      out `shouldBe` ""
      err `shouldContain` "No paths given and no rzk.yaml found"
      err `shouldNotContain` "CallStack"

    it "rejects conflicting format options without a backtrace" $ do
      (code, out, err) <- run "." ["format", "--check", "--write"]
      code `shouldBe` ExitFailure 1
      out `shouldBe` ""
      err `shouldContain` "mutually exclusive"
      err `shouldNotContain` "CallStack"

  describe "typecheck --json" $ do
    let unfinished = "syntax error at line 2, column 27: incomplete command after `:='"
        checkError :: [FilePath] -> String -> FilePath -> Maybe (Int, Int) -> String -> Expectation
        checkError paths input file position message = do
          (code, out, err) <- readProcessWithExitCode exe ("typecheck" : "--json" : paths) input
          code `shouldBe` ExitFailure 1
          eitherDecodeStrict' (T.encodeUtf8 (T.pack out)) `shouldBe` Right
            [ object
                [ "code" .= ("parse-error" :: String)
                , "severity" .= ("error" :: String)
                , "message" .= message
                , "location" .= object
                    [ "file" .= file
                    , "line" .= (fst <$> position)
                    , "column" .= (snd <$> position)
                    ]
                , "hole" .= Null
                ]
            ]
          err `shouldNotContain` "CallStack"

    forM_ ["classic", "nbe"] $ \checker ->
      it ("includes the replacement and range for ≥ on stdin with " ++ checker) $ do
        let input = "#lang rzk-1\n#def le (t s : 2) : TOPE := t ≥ s\n"
            cmd = proc exe ["typecheck", "--json", "--checker", checker]
            checkOutput out = case eitherDecodeStrict' out of
              Right [d] -> parseMaybe (withObject "diagnostic" (.: "fixes")) d `shouldBe` Just
                [object [ "title" .= ("Swap operands and use ≤" :: String)
                        , "replacement" .= ("s ≤ t" :: String)
                        , "range" .= object ["start" .= [2, 29 :: Int], "end" .= [2, 34 :: Int]] ]]
              _ -> expectationFailure (show out)
        -- The parent process can have a non-UTF-8 locale on Windows.
        withCreateProcess cmd { std_in = CreatePipe, std_out = CreatePipe } $
          \mIn mOut _ ph -> case (mIn, mOut) of
            (Just hin, Just hout) -> do
              BS.hPut hin (T.encodeUtf8 input)
              hClose hin
              result <- BS.hGetContents hout
              waitForProcess ph `shouldReturn` ExitFailure 1
              checkOutput result
            _ -> expectationFailure "Expected pipes for both stdin and stdout"

    it "names the offending character on stdin" $
      checkError [] "#lang rzk-1\n#def f (t s : 2) : TOPE := (t - s)\n" "<stdin>" (Just (2, 31))
        "lexical error at line 2, column 31: unexpected `-'"

    it "reports the failing file" $ do
      path <- makeAbsolute "test/files/unfinished.rzk"
      checkError [path] "" path (Just (2, 27)) unfinished

    it "reports a syntax error on stdin" $ do
      input <- readFile "test/files/unfinished.rzk"
      checkError [] input "<stdin>" (Just (2, 27)) unfinished

    it "reports an unmatched closing parenthesis without a backtrace" $
      checkError [] "#lang rzk-1\n)\n" "<stdin>" (Just (2, 1))
        "Layout error: found ) at line 2, column 1 without an explicit layout block."

    it "does not report a later lexer failure in a layout error" $
      checkError [] "#lang rzk-1\n) -\n" "<stdin>" (Just (2, 1))
        "Layout error: found ) at line 2, column 1 without an explicit layout block."

    it "keeps the source name when the parser has no position" $
      checkError [] "" "<stdin>" Nothing "syntax error at end of file"
