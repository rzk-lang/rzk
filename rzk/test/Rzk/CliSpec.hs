{-# LANGUAGE OverloadedStrings #-}

-- | End-to-end tests for the rzk executable.
module Rzk.CliSpec (spec) where

import           Control.Monad              (forM_)
import           Data.Aeson                 (encode)
import qualified Data.ByteString.Lazy.Char8 as BL8
import           System.Directory           (doesFileExist)
import           System.Environment         (getExecutablePath)
import           System.Exit                (ExitCode (..))
import           System.FilePath            (takeDirectory, takeExtension,
                                             (<.>), (</>))
import           System.Process             (readProcessWithExitCode)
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
