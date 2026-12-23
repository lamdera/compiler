{-# LANGUAGE OverloadedStrings #-}

module Test.BackendCrash where

{-| An app whose user code throws keeps running: the crash guards in the injection
(extra/Lamdera/Injection.hs) and the errorHandler init option (elm/core, Platform.js).
Compiles test/backend-crash as a backend and as a frontend, in dev and --optimize modes, and
runs it under node with stand-ins for the runtime globals (test/backend-crash/harness.js).
The runtime's test/frontend-crash does a whole app in a browser, and `lamdera live`.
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
  requireBinaryOnPath "node" $ do
    fixture <- io $ Lamdera.Relative.requireDir "test/backend-crash"
    let elmHome = fixture ++ "/elm-home"
    -- One ELM_HOME for the four builds: each download is one more that can time out
    io $ rmdir elmHome
    results <- mapM (\(main_, variant, optimize) -> runHarness fixture elmHome main_ variant optimize)
      [ ("LBR", "dev", False)
      , ("LBR", "prod", True)
      , ("LFR", "dev", False)
      , ("LFR", "prod", True)
      ]
    io $ rmdir elmHome

    mapM_ (\(label, exit, out) ->
        scope label $
          if exit == Exit.ExitSuccess
            then ok
            else crash $ "harness failed for " ++ label ++ ":\n" ++ take 4000 out
      ) (concat results)


runHarness :: FilePath -> FilePath -> String -> String -> Bool -> Test [(String, Exit.ExitCode, String)]
runHarness fixture elmHome main_ variant optimize = do
  let
    project = fixture ++ "/" ++ variant
    elmStuff = project ++ "/elm-stuff"
    output = elmStuff ++ "/out.js"

  _ <- ioSilenced $ do
    rmdir elmStuff
    seedElmHome project elmHome
    Test.Helpers.withElmHome elmHome $
      Ext.Common.withProjectRoot project $
        Make.run ["../src/" ++ main_ ++ ".elm"] $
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
      pure (main_ ++ " " ++ variant ++ " " ++ where_, exit, out <> err)
    ) ["direct", "later", "sync", "tick", "task", "port", "subscriptions"]

  io $ rmdir elmStuff
  pure results
