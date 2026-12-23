{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module Test.Helpers where

import qualified Control.Exception as Exception
import System.FilePath ((</>))
import Data.Text as T
import qualified Data.Text.Encoding as T

import qualified EasyTest

import Lamdera
import Test.Main (captureProcessResult)
import qualified Test.Main
import qualified Ext.Common
import qualified Lamdera.Relative
import qualified System.Directory as Dir
import qualified System.IO.Temp as Temp



{-| A test that needs a program. Without it the test fails: one that is left out looks like
one that passed.
-}
requireBinaryOnPath :: String -> EasyTest.Test a -> EasyTest.Test a
requireBinaryOnPath name test = do
  found <- EasyTest.io $ Dir.findExecutable name
  case found of
    Just _ -> test
    Nothing ->
      EasyTest.crash $ name ++ " is not on PATH, and this test needs it. See test/README.md for what the tests need."


{-| Runs a test on a copy of a project of ours, for what writes to the project. -}
withProjectCopy :: FilePath -> (FilePath -> EasyTest.Test a) -> EasyTest.Test a
withProjectCopy fixture test = do
  source <- EasyTest.io $ Lamdera.Relative.requireDir fixture
  tmp <- EasyTest.io Temp.getCanonicalTemporaryDirectory
  EasyTest.using
    (do dir <- Temp.createTempDirectory tmp "lamdera-test"
        _ <- Ext.Common.bash $ "cp -R " <> source <> " " <> dir </> "project" <> " && rm -rf " <> dir </> "project" </> "elm-stuff"
        pure dir
    )
    Dir.removeDirectoryRecursive
    (\dir -> test (dir </> "project"))


aggressiveCacheClear :: FilePath -> IO ()
aggressiveCacheClear project = do
  rmdir $ project </> "elm-stuff"
  rmdir "~/.elm"
  rmdir "~/elm-home-elmx-test" -- @TODO test without clean cache as well


withDebug :: IO a -> IO a
withDebug io = do
  withEnvVars [ ("LDEBUG", "1") ] io


withDebugPkg :: IO a -> IO a
withDebugPkg io = do
  overrides <- Lamdera.Relative.requireDir "~/lamdera/overrides"
  withEnvVars [ ("LDEBUG", "1"), ("LOVR", overrides) ] io


withElmHome :: String -> IO a -> IO a
withElmHome elmHomePath io = do
  withEnvVars [ ("ELM_HOME", elmHomePath) ] io


withTestEnv :: EasyTest.Test a -> EasyTest.Test a
withTestEnv test = do
  EasyTest.io $ do
    setEnv "LDEBUG" "1"
    setEnv "LTEST" "1"
    overrides <- Lamdera.Relative.requireDir "~/lamdera/overrides"
    setEnv "LOVR" overrides
  res <- test
  EasyTest.io $ do
    unsetEnv "LDEBUG"
    unsetEnv "LTEST"
    unsetEnv "LOVR"
  pure res


withProdMode :: IO a -> IO a
withProdMode io =
  -- The presence of LAMDERA_APP_NAME causes lamdera check to decide we're in production mode
  withEnvVars [ ("LDEBUG", "1"), ("LAMDERA_APP_NAME", "test-local") ] io


{-| Puts the variables back when the action throws too: a build that fails exits, and with
its ELM_HOME left set every later test would build with that one.
-}
withEnvVars :: [(String, String)] -> IO a -> IO a
withEnvVars vars io = do
  originalVars <- traverse (\(k, _) -> (k,) <$> lookupEnv k) vars
  traverse (uncurry setEnv) vars
  io `Exception.finally` traverse (uncurry forceEnv) originalVars


cp :: String -> String -> IO ()
cp src_ dest = do
  src <- Lamdera.Relative.requireFile "cp" src_
  Lamdera.copyFile src dest


rm :: String -> IO ()
rm path_ = do
  path <- Lamdera.Relative.requireFile "rm" path_
  Lamdera.remove path


catchOutput :: IO () -> EasyTest.Test Text
catchOutput action = do
  -- https://hackage.haskell.org/package/main-tester-0.2.0.1/docs/Test-Main.html
  pr <- EasyTest.io $ captureProcessResult action
  -- EasyTest.io $ hindent pr
  pure $ T.pack $ show pr


catchOutputStdErr :: IO () -> EasyTest.Test Text
catchOutputStdErr action = do
  -- https://hackage.haskell.org/package/main-tester-0.2.0.1/docs/Test-Main.html
  pr <- EasyTest.io $ captureProcessResult action
  -- @TODO improve this to actually pull out values
  pure $ T.decodeUtf8 $ Test.Main.prStderr pr


captureProcessOutput action = do
    pr <- captureProcessResult action
    -- hindent pr
    pure $ T.pack $ show pr

