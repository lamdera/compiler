module Test.ElmHome (seedElmHome) where

{-| Package sources for the tests that build with an ELM_HOME of their own.

Those tests need the packages compiled by the compiler under test. They don't need them
downloaded again: a run used to make some 600 requests, and one that timed out failed a
test. So the sources and the package list are kept in one place (`lamdera-tests` in the
user's cache directory, `~/.cache` by default), and copied from there. Never the compiled
artifacts. Lamdera's package replacements are applied when a package is compiled, so the
sources are the same for every version of the compiler.
-}

import qualified Control.Concurrent as Concurrent
import Control.Monad (unless)
import qualified Data.Map as Map
import qualified System.Directory as Dir
import qualified System.FileLock as Lock
import System.FilePath ((</>), takeDirectory)
import qualified System.Process as Process

import qualified Elm.Details as Details
import qualified Elm.Outline as Outline
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Exit.Help as Help
import qualified Root as R

import Lamdera (rmdir)
import Test.Helpers (withElmHome)


{-| Puts what the project's elm.json asks for in this ELM_HOME, downloading only what no
earlier test or run did. Removes the project's elm-stuff if it had to download.
-}
seedElmHome :: FilePath -> FilePath -> IO ()
seedElmHome project elmHome = do
  base <- Dir.getXdgDirectory Dir.XdgCache "lamdera-tests"
  Dir.createDirectoryIfMissing True base
  let shared = base </> "elm-home"
  -- Test runs may share it
  Lock.withFileLock (base </> "lock") Lock.Exclusive $ \_ -> do
    complete <- withElmHome shared (hasPackages project)
    unless complete $ withElmHome shared (download project 1)
    from <- withElmHome shared packagesDir
    to <- withElmHome elmHome packagesDir
    Process.callProcess "cp" ["-R", from </> ".", to]


packagesDir :: IO FilePath
packagesDir =
  takeDirectory . R.registry <$> R.getPackageCache


hasPackages :: FilePath -> IO Bool
hasPackages project = do
  cache <- R.getPackageCache
  result <- Outline.read (R.fromFilePath project) False
  case result of
    Right (Outline.App (Outline.AppOutline _ _ direct indirect testDirect testIndirect)) -> do
      registry <- Dir.doesFileExist (R.registry cache)
      sources <- mapM (\(pkg, vsn) -> Dir.doesDirectoryExist (R.package cache pkg vsn </> "src")) $
        concatMap Map.toList [direct, indirect, testDirect, testIndirect]
      pure (registry && and sources)

    _ ->
      ioError $ userError $ "expected an application's elm.json in " ++ project


{-| The compiler's own download, tried again when it fails: it keeps the packages it got. -}
download :: FilePath -> Int -> IO ()
download project attempt = do
  let root = R.fromFilePath project
  result <- R.withRootLock root $ \writer stuff -> Details.load writer Reporting.silent root stuff
  dir <- packagesDir
  Process.callProcess "find" [dir, "-name", "artifacts.*", "-delete"]
  rmdir (project </> "elm-stuff")
  case result of
    Right _ ->
      pure ()

    Left problem
      | attempt < 6 -> do
          Concurrent.threadDelay (2 ^ attempt * 1000000)
          download project (attempt + 1)

      | otherwise ->
          ioError $ userError $ "could not download the packages of " ++ project ++ ":\n"
            ++ Help.toString (Help.reportToDoc (Exit.toDetailsReport problem))
