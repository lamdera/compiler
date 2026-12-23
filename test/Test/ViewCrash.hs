{-# LANGUAGE OverloadedStrings #-}

module Test.ViewCrash where

{-| A `view` that throws leaves the last good view on the page and reports the error, and the
next view that doesn't throw is drawn: also when it is a lazy function that throws, or the
browser in the middle of changing the DOM, and after a hot reload. Compiles test/view-crash in
dev and --optimize modes and runs it under node on a fake DOM (test/view-crash/harness.js).
test/view-crash/chrome.js runs the same checks in a real Chrome, by hand.
-}

import qualified System.Exit as Exit

import Lamdera
import EasyTest
import Test.ElmHome (seedElmHome)
import Test.Helpers

import Make (Flags(..))
import qualified Make
import qualified Ext.Common
import qualified Lamdera.Relative


suite :: Test ()
suite =
  tests
    [ scope "view that throws, dev build" $ requireBinaryOnPath "node" $ runHarness "dev" False
    , scope "view that throws, --optimize build" $ requireBinaryOnPath "node" $ runHarness "prod" True
    ]


runHarness :: String -> Bool -> Test ()
runHarness variant optimize = do
  fixture <- io $ Lamdera.Relative.requireDir "test/view-crash"
  let
    project = fixture ++ "/" ++ variant
    elmHome = project ++ "/elm-home"
    elmStuff = project ++ "/elm-stuff"
    output = elmStuff ++ "/out.js"

  _ <- ioSilenced $ do
    rmdir elmHome
    rmdir elmStuff
    seedElmHome project elmHome
    Test.Helpers.withElmHome elmHome $
      Ext.Common.withProjectRoot project $
        Make.run ["../src/Main.elm", "../src/Element.elm"] $
          Make.Flags
            { _debug = False
            , _optimize = optimize
            , _output = Just (Make.JS "elm-stuff/out.js")
            , _report = Nothing
            , _docs = Nothing
            , _noWire = True
            , _optimizeLegible = False
            , _esm = False
            }

  (exit, out, err) <- io $ Ext.Common.cq_ "node" [fixture ++ "/harness.js", output, variant] ""

  io $ rmdir elmHome
  io $ rmdir elmStuff

  if exit == Exit.ExitSuccess
    then ok
    else crash $ "harness failed for " ++ variant ++ ":\n" ++ take 4000 (out <> err)
