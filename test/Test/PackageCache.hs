{-# LANGUAGE OverloadedStrings #-}

{-| The package cache is never left with half a package.

A package directory whose src/ exists counts as complete (Elm.Details.verifyDep), so one
with modules missing is PROBLEM BUILDING DEPENDENCIES on every build after.
-}
module Test.PackageCache where

import qualified Codec.Archive.Zip as Zip
import Control.Exception (SomeException, try)
import qualified Data.List as List
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import EasyTest

import qualified Http
import qualified Lamdera.CLI.Reset as Reset


all = EasyTest.run suite


suite :: Test ()
suite = tests
  [ scope "a downloaded package is unpacked whole" $ do
      (files, leftover) <- io $ withSystemTempDirectory "lamdera-package" $ \dir -> do
        -- the solver may have cached elm.json there already
        writeFile (dir </> "elm.json") "old"
        Http.writePackage dir (archive [entry "src/Main.elm" "main", entry "src/A/B.elm" "b", entry "tests/T.elm" "t"])
        (,) <$> mapM readFile' [ dir </> "elm.json", dir </> "src" </> "Main.elm", dir </> "src" </> "A" </> "B.elm" ]
            <*> Dir.listDirectory dir
      expectEqual files ["{}", "main", "b"]
      expectEqual (length leftover) 2 -- elm.json and src

  , scope "a download cut short leaves no src, and the next one succeeds" $ do
      (failed, srcAfterFailure, files) <- io $ withSystemTempDirectory "lamdera-package" $ \dir -> do
        let broken = Zip.toEntry "root/src/B.elm" 0 (error "cut short")
        failed <- try (Http.writePackage dir (archive [entry "src/A.elm" "a", broken])) :: IO (Either SomeException ())
        srcAfterFailure <- Dir.doesDirectoryExist (dir </> "src")
        Http.writePackage dir (archive [entry "src/C.elm" "c"])
        files <- Dir.listDirectory (dir </> "src")
        pure (either (const True) (const False) failed, srcAfterFailure, files)
      expectEqual failed True
      expectEqual srcAfterFailure False
      expectEqual (List.sort files) ["A", "C.elm", "Elm"] -- A and Elm are directories of the archive

  , scope "a package with files missing or cut short is damaged, one that was edited is not" $ do
      let
        whole = [entry "src/A.elm" "module A", entry "src/Elm/Kernel/A.js" "function", entry "tests/T.elm" "t"]
        damagedAfter change = withSystemTempDirectory "lamdera-package" $ \dir -> do
          Http.writePackage dir (archive whole)
          change dir
          Http.isDamagedPackage dir (archive whole)
      results <- io $ mapM damagedAfter
        [ \_ -> pure ()
        , \dir -> writeFile (dir </> "src" </> "A.elm") "module A edited"
        , \dir -> Dir.removeFile (dir </> "src" </> "A.elm")
        , \dir -> Dir.removeFile (dir </> "src" </> "Elm" </> "Kernel" </> "A.js")
        , \dir -> Dir.removeFile (dir </> "elm.json")
        , \dir -> writeFile (dir </> "src" </> "A.elm") "mod"
        , \dir -> writeFile (dir </> "src" </> "A.elm") ""
        , \dir -> writeFile (dir </> "src" </> "A.elm") "\0\0\0\0\0\0\0\0"
        ]
      expectEqual results [False, False, True, True, True, True, True, True]

  , scope "removeAllOrNothing removes a directory" $ do
      result <- io $ withSystemTempDirectory "lamdera-reset" $ \dir -> do
        let home = dir </> "elm"
        Dir.createDirectoryIfMissing True (home </> "0.19.3" </> "packages")
        writeFile (home </> "0.19.3" </> "packages" </> "registry.dat") "x"
        removed <- Reset.removeAllOrNothing home
        left <- Dir.listDirectory dir
        pure (removed, left)
      expectEqual result (True, [])

  , scope "removeAllOrNothing leaves a directory it can't move complete" $ do
      result <- io $ withSystemTempDirectory "lamdera-reset" $ \dir -> do
        let home = dir </> "elm"
        Dir.createDirectory home
        writeFile (home </> "registry.dat") "x"
        -- the parent being read-only stands in for Windows' files in use
        permissions <- Dir.getPermissions dir
        Dir.setPermissions dir (Dir.setOwnerWritable False permissions)
        removed <- Reset.removeAllOrNothing home
        Dir.setPermissions dir permissions
        left <- Dir.listDirectory home
        pure (removed, left)
      expectEqual result (False, ["registry.dat"])
  ]


readFile' :: FilePath -> IO String
readFile' path = do
  text <- readFile path
  length text `seq` pure text


entry path text =
  Zip.toEntry ("root/" <> path) 0 text


archive entries =
  foldr Zip.addEntryToArchive Zip.emptyArchive $
    [ Zip.toEntry "root/" 0 "", Zip.toEntry "root/src/" 0 "", Zip.toEntry "root/src/A/" 0 "", Zip.toEntry "root/src/Elm/Kernel/" 0 "", Zip.toEntry "root/elm.json" 0 "{}" ]
    ++ entries
