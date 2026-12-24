{-# LANGUAGE OverloadedStrings #-}

module Test.PrintFailure where

{-| The thread that prints the progress of a build holds a token while it does, and the end
of the build waits for it. When printing fails (`lamdera make --output=elm.js | true`, a full
disk) the token has to come back: the JS was written, but the command ended with "thread
blocked indefinitely in an MVar operation" and exit code 1.
-}

import Control.Concurrent (threadDelay)
import System.Timeout (timeout)

import EasyTest

import qualified Data.NonEmptyList as NE
import qualified Reporting


all = EasyTest.run suite


suite :: Test ()
suite =
  tests
    [ scope "of the result of a build" $ do
        ended <- io $ do
          style <- Reporting.terminal
          _ <- Reporting.trackBuild style $ \_ -> do
            started
            pure (unprintable :: Reporting.BResult ())
          theEnd style
        expectEqual (Just ()) ended

    , scope "of the progress of the dependencies" $ do
        ended <- io $ do
          style <- Reporting.terminal
          Reporting.trackDetails style $ \key -> do
            started
            Reporting.report key unprintable
          theEnd style
        expectEqual (Just ()) ended
    ]
  where
    -- fails in the thread that prints, like a stdout that is gone, and leaves the suite its own
    unprintable = error "this can't be printed"

    -- time for that thread to take the token
    started = threadDelay 100000

    theEnd style = do
      started
      timeout 10000000 $ Reporting.reportGenerate style (NE.List "Main" []) "elm.js"
