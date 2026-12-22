{-# LANGUAGE OverloadedStrings #-}

{-| The REPL worker of `lamdera live` reads the package artifacts this compiler writes, by
name. test/repl-worker/run.sh checks what the REPL answers, against a real binary.
-}
module Test.ReplWorker where

import qualified Data.ByteString.Char8 as BS

import EasyTest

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
  ]


occurrences :: BS.ByteString -> BS.ByteString -> Int
occurrences needle haystack =
  case BS.breakSubstring needle haystack of
    (_, rest) | BS.null rest -> 0
              | otherwise -> 1 + occurrences needle (BS.drop (BS.length needle) rest)
