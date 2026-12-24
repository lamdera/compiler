{-# LANGUAGE OverloadedStrings #-}

module Test.LiveTimeline where

{-| `lamdera timeline`:

- extra/timeline.js under node, with an app compiled with the harness of `lamdera live`: see
  test/timeline/harness.js
-}

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BSL
import qualified Data.NonEmptyList as NE
import System.Exit (ExitCode(..))
import System.FilePath ((</>))

import EasyTest
import Lamdera
import Test.ElmHome (seedElmHome)
import Test.Helpers

import qualified Build
import qualified Elm.Details as Details
import qualified Ext.Common
import qualified Generate
import qualified Lamdera.CLI.Live
import qualified Lamdera.Relative
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified Root as R


suite :: Test ()
suite =
  tests
    [ scope "an app under node" $ requireBinaryOnPath "node" underNode
    ]



-- UNDER NODE


underNode :: Test ()
underNode = do
  fixture <- io $ Lamdera.Relative.requireDir "test/timeline"
  withProjectCopy "test/timeline" $ \project -> do
    let
      elmHome = project </> "elm-home"
      page = project </> "app.js"
    _ <- ioSilenced $ seedElmHome project elmHome
    built <- ioSilenced $ withElmHome elmHome $ buildLive project
    either crash (io . BS.writeFile page) built
    (exit, out, err) <- io $ Ext.Common.cq_ "node" [fixture </> "harness.js", page] ""
    if exit == ExitSuccess then ok else crash (out ++ err)


{-| What Develop.compile does for `lamdera live`, the JS without the page around it. -}
buildLive :: FilePath -> IO (Either String BS.ByteString)
buildLive project = do
  result <-
    Ext.Common.withProjectRoot project $ do
      harness <- Lamdera.CLI.Live.prepareLocalDev project
      let root = R.fromFilePath project
      R.withRootLock root $ \writer stuff ->
        Task.run $
          do  details <- Task.eio Exit.ReactorBadDetails $ Details.load writer Reporting.silent root stuff
              artifacts <- Task.eio Exit.ReactorBadBuild $ Build.fromPaths writer Reporting.silent root stuff details (NE.List harness [])
              Task.mapError Exit.ReactorBadGenerate $ Generate.dev stuff details artifacts
  pure $
    case result of
      Right javascript -> Right (BSL.toStrict (B.toLazyByteString javascript))
      Left exit -> Left (Exit.toString (Exit.reactorToReport exit))
