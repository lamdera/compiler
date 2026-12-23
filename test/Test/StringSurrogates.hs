{-# LANGUAGE OverloadedStrings #-}

module Test.StringSurrogates where

{-| Our elm/core's String functions on lone surrogates (half of a surrogate pair), which
made String.any, all and foldr run off the start of the string: an endless loop in dev, a
TypeError under --optimize. Compiles test/string-surrogates both ways and runs it under
node (test/string-surrogates/harness.js).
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
    [ scope "lone surrogates, dev build" $ requireBinaryOnPath "node" $ runHarness "dev" False
    , scope "lone surrogates, --optimize build" $ requireBinaryOnPath "node" $ runHarness "prod" True
    ]


runHarness :: String -> Bool -> Test ()
runHarness variant optimize = do
  fixture <- io $ Lamdera.Relative.requireDir "test/string-surrogates"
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

  -- A timer inside node can't end the loop this is about, so perl's alarm does
  (exit, out, err) <- io $ Ext.Common.cq_ "perl" ["-e", "alarm 20; exec @ARGV", "node", fixture ++ "/harness.js", output] ""

  io $ rmdir elmHome
  io $ rmdir elmStuff

  if exit == Exit.ExitSuccess
    then ok
    else crash $ "harness failed for " ++ variant ++ " (killed by the alarm if there is no output: an endless loop):\n" ++ take 4000 (out <> err)
