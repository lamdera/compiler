{-# LANGUAGE OverloadedStrings #-}

{-| The REPL worker of `lamdera live` reads the package artifacts this compiler writes, by
name. test/repl-worker/run.sh checks what the REPL answers, against a real binary.
-}
module Test.ReplWorker where

import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as LBS
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import EasyTest

import qualified Json.Encode as JE
import qualified Lamdera.Relative
import qualified Lamdera.Repl
import qualified Lamdera.Version


all = EasyTest.run suite


suite :: Test ()
suite = tests
  [ scope "the embedded worker reads this version's artifacts, and no other's" $ do
      expect (BS.pack Lamdera.Version.artifacts `BS.isInfixOf` Lamdera.Repl.lamderaReplSrc)
      expectEqual (occurrences "artifacts.lamdera-" Lamdera.Repl.lamderaReplSrc) 1

  , scope "the committed worker names no version, so a release can't embed an old one" $ do
      path <- io $ Lamdera.Relative.requireFile "Test.ReplWorker" "extra/dist/repl-worker.js"
      dist <- io $ BS.readFile path
      expectEqual (occurrences "artifacts.x.dat" dist) 1
      expectEqual (occurrences "artifacts.lamdera-" dist) 0

  , scope "a project with links to nothing or back up is listed without them" $ do
      listing <- io $ withSystemTempDirectory "lamdera-repl" $ \dir -> do
        Dir.createDirectoryIfMissing True (dir </> "src" </> "Sub")
        Dir.createDirectory (dir </> "shared")
        writeFile (dir </> "elm.json") "{}"
        writeFile (dir </> "src" </> "Types.elm") "module Types exposing (..)"
        writeFile (dir </> "shared" </> "Shared.elm") "module Shared exposing (..)"
        Dir.createFileLink "nowhere" (dir </> "dangling")
        Dir.createDirectoryLink ".." (dir </> "src" </> "Sub" </> "up")
        Dir.createDirectoryLink (".." </> ".." </> "..") (dir </> "src" </> "Sub" </> "above")
        Dir.createDirectoryLink (".." </> "shared") (dir </> "src" </> "linked")
        LBS.toStrict . B.toLazyByteString . JE.encode <$> Lamdera.Repl.serveDir dir
      let count name = occurrences ("\"" <> name <> "\"") listing
      expectEqual (map count ["elm.json", "Types.elm", "Shared.elm", "linked"]) [1, 1, 2, 1]
      expectEqual (map count ["dangling", "up", "above"]) [0, 0, 0 :: Int]
  ]


occurrences :: BS.ByteString -> BS.ByteString -> Int
occurrences needle haystack =
  case BS.breakSubstring needle haystack of
    (_, rest) | BS.null rest -> 0
              | otherwise -> 1 + occurrences needle (BS.drop (BS.length needle) rest)
