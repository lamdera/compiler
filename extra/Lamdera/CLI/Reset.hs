{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Lamdera.CLI.Reset where

import qualified Data.Text as T
import qualified Data.List as List
import Control.Exception (IOException, try)
import System.FilePath ((</>))
import qualified System.FilePath as FP
import qualified System.Directory as Dir

import qualified Root
import qualified Reporting
import qualified Reporting.Doc as D

import Lamdera
import Lamdera.Progress
import qualified Lamdera.CLI.Login
import qualified Lamdera.Version


run :: () -> () -> IO ()
run () () = do
  debug_ "Starting reset..."

  elmHome <- Root.getElmHomePath
  legacyElmHome <- Dir.getAppUserDataDirectory "lamdera"
  root <- getProjectRootMaybe
  let
    elmStuff = (root & withDefault "./") </> "elm-stuff"
    lamderaLegacy = (root & withDefault "./") </> "lamdera-stuff"
    lamderaCliLogin = elmHome </> Lamdera.CLI.Login.tokenFile

  progress "Here is the plan:\n"

  if List.isInfixOf [ostype] [MacOS, Linux]
    then
      report $ D.fillSep ["-", D.yellow "Remove artifacts in", D.fromChars elmHome]
    else
      planNukeDir elmHome ""

  planNukeFile lamderaCliLogin ""
  planNukeDir elmStuff ""
  planNukeDir legacyElmHome "(Legacy)"
  planNukeDir lamderaLegacy "(Legacy)"

  progress ""

  onlyWhen_ (not <$> doesDirectoryExist elmStuff) $ do
    report $ D.fillSep [D.red "Warning:", "you're","not","in","an","Elm","project","folder,", "so","I","can","only","reset","the","global","Elm","cache."]
    progress ""

  approveReset <- Reporting.ask $
    D.fillSep [ "Shall I proceed?", D.red "(this cannot be undone)", "[Y/n]: " ]

  if approveReset
    then do
      if List.isInfixOf [ostype] [MacOS, Linux]
        then do
          progress $ "Removing artifacts in " <> elmHome
          let packageDir = elmHome </> Lamdera.Version.elm </> "packages"
          onlyWhen_ (doesDirectoryExist packageDir) $ do
            callCommand $ "find " <> packageDir <> " | grep 'artifacts.*\\.dat' | xargs rm -r"
        else
          nukeElmHome elmHome

      nukeFile lamderaCliLogin
      nukeDir elmStuff
      nukeDir legacyElmHome
      nukeDir lamderaLegacy

    else
      progress "\nOkay, I did not reset anything."

  pure ()


planNukeDir dir suffix =
  onlyWhen_ (doesDirectoryExist dir) $ do
    report $ D.fillSep ["-", D.red "Remove", D.fromChars dir, suffix]

planNukeFile file suffix =
  onlyWhen_ (doesFileExist file) $ do
    report $ D.fillSep ["-", D.red "Remove", D.fromChars file, suffix]

nukeDir dir =
  onlyWhen_ (doesDirectoryExist dir) $ do
    progress $ "Removing " <> dir
    rmdir dir

-- Windows refuses to delete a file another program has open (a running `lamdera live`,
-- an editor's Elm plugin), which would stop a recursive delete halfway and leave packages
-- with some of their modules missing: PROBLEM BUILDING DEPENDENCIES from then on. Renaming
-- the directory fails for the same reason, but before anything is deleted.
nukeElmHome elmHome =
  onlyWhen_ (doesDirectoryExist elmHome) $ do
    progress $ "Removing " <> elmHome
    removed <- removeAllOrNothing elmHome
    onlyWhen (not removed) $ do
      report $ D.fillSep $
        [ D.red "Warning:" ] ++ (fmap D.fromChars $ words $
          "I could not remove " <> elmHome <> " because another program is using it, so I left all of it in place. "
          <> "Stop any running `lamdera live` and close your editor, then run `lamdera reset` again.")


-- | Whether the directory is gone from its path. False leaves it complete.
removeAllOrNothing :: FilePath -> IO Bool
removeAllOrNothing dir = do
  let doomed = FP.dropTrailingPathSeparator dir <> ".removing"
  renamed <- try $ do
    Dir.removePathForcibly doomed
    Dir.renameDirectory dir doomed
  case renamed of
    Left (_ :: IOException) ->
      pure False

    Right () -> do
      -- Whatever can't be deleted now is out of the way, and goes with the next reset
      _ <- try (Dir.removePathForcibly doomed) :: IO (Either IOException ())
      pure True


nukeFile file =
  onlyWhen_ (doesFileExist file) $ do
    progress $ "Removing " <> file
    remove file
