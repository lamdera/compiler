{-# LANGUAGE OverloadedStrings #-}

module Test.DrawOrder where

{-| Effects run after drawing: a port that waits a frame with requestAnimationFrame, and
Browser.Dom.focus and friends, see what the update that sent them drew. The Cmds of an update
triggered from within a draw (by a custom element) still come after those of the update being
drawn. Compiles test/draw-order in dev and --optimize modes and runs it under node
(test/draw-order/harness.js), in dev after a hot reload too.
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
    [ scope "draw before effects, dev build" $ requireBinaryOnPath "node" $ runHarness "dev" False
    , scope "draw before effects, --optimize build" $ requireBinaryOnPath "node" $ runHarness "prod" True
    ]


runHarness :: String -> Bool -> Test ()
runHarness variant optimize = do
  fixture <- io $ Lamdera.Relative.requireDir "test/draw-order"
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
        Make.run ["../src/Main.elm"] $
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
