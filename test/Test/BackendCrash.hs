{-# LANGUAGE OverloadedStrings #-}

module Test.BackendCrash where

{-| A backend whose user code throws keeps running: the crash guards in the backend injection
(extra/Lamdera/Injection.hs) and the errorHandler init option (elm/core, Platform.js).
Compiles test/backend-crash in dev and --optimize modes and runs it under node with
stand-ins for the runtime globals (test/backend-crash/harness.js).
-}

import qualified System.Exit as Exit

import Lamdera
import EasyTest
import Test.Helpers

import Make (Flags(..))
import qualified Make
import qualified Ext.Common
import qualified Lamdera.Relative


suite :: Test ()
suite =
  tests
    [ scope "backend crash, dev build" $ requireBinaryOnPath "node" $ runHarness "dev" False
    , scope "backend crash, --optimize build" $ requireBinaryOnPath "node" $ runHarness "prod" True
    ]


runHarness :: String -> Bool -> Test ()
runHarness variant optimize = do
  fixture <- io $ Lamdera.Relative.requireDir "test/backend-crash"
  let
    project = fixture ++ "/" ++ variant
    elmHome = project ++ "/elm-home"
    elmStuff = project ++ "/elm-stuff"
    output = elmStuff ++ "/out.js"

  _ <- ioSilenced $ do
    rmdir elmHome
    rmdir elmStuff
    Test.Helpers.withElmHome elmHome $
      Ext.Common.withProjectRoot project $
        Make.run ["../src/LBR.elm"] $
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

  results <- io $ mapM (\where_ -> do
      (exit, out, err) <- Ext.Common.cq_ "node" [fixture ++ "/harness.js", output, where_] ""
      pure (where_, exit, out <> err)
    ) ["direct", "later", "sync", "tick", "task", "port", "subscriptions"]

  io $ rmdir elmHome
  io $ rmdir elmStuff

  mapM_ (\(where_, exit, out) ->
      scope where_ $
        if exit == Exit.ExitSuccess
          then ok
          else crash $ "harness failed for " ++ variant ++ " " ++ where_ ++ ":\n" ++ take 4000 out
    ) results
