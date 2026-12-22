{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Lamdera.Repl (serve, serveDir, lamderaReplSrc) where

import Control.Exception (IOException, try)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.FileEmbed
import qualified Data.List as List
import qualified Data.Maybe as Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time.Clock.POSIX as P
import qualified Language.Haskell.TH as TH
import Language.Haskell.TH.Syntax (addDependentFile)
import qualified Snap.Core as S
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.FilePath as FP

import qualified Build
import qualified Data.NonEmptyList as NE
import qualified Elm.Details as Details
import qualified Generate
import qualified Json.Encode as JE
import qualified Json.String as JS
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified File
import qualified Root as R

import qualified Lamdera
import qualified Lamdera.Relative
import qualified Ext.Common
import qualified Lamdera.Version
import qualified Lamdera.CLI.LocalOnly as LocalOnly



-- WEB SERVER


serve :: FilePath -> (B.Builder -> S.Snap ()) -> (B.Builder -> S.Snap ()) -> S.Snap ()
serve root jsonResponse error404 = do
  request <- S.getRequest
  let path = TE.decodeUtf8 $ S.rqPathInfo request
  if path == "_repl-worker.js"
    then do
      S.modifyResponse (S.setContentType "text/javascript;charset=utf-8")
      S.writeBS Lamdera.Repl.lamderaReplSrc
    else
      serveFiles root jsonResponse error404 path



-- BUILD REPL WORKER


lamderaReplSrc :: BS.ByteString
lamderaReplSrc = $(do

  let mainPaths = NE.singleton "src/Repl/Worker.elm"

  -- addDependentFile: without it GHC doesn't rebuild this module when only the worker
  -- changed, and an incremental build embeds the old one
  let
    elmFiles dir = do
      entries <- fmap (dir </>) <$> Dir.listDirectory dir
      concat <$> mapM
        (\path -> do
          isDir <- Dir.doesDirectoryExist path
          if isDir then elmFiles path else pure [ path | FP.takeExtension path == ".elm" ]
        )
        entries
  workerFiles <- TH.runIO $ mapM Lamdera.Relative.requireDir
    [ "vendor" </> "elm-repl-worker" </> "src", "vendor" </> "elm-repl-worker" </> "compiler" </> "src" ]
      >>= fmap concat . mapM elmFiles
  mapM_ addDependentFile workerFiles
  usesDist <- TH.runIO $ (== Just "true") <$> Lamdera.lookupEnv "GITHUB_ACTIONS"
  if usesDist then addDependentFile ("extra" </> "dist" </> "repl-worker.js") else pure ()

  compilerResult <- TH.runIO $ do
    putStr "-- Compiling `src/Repl/Worker.elm` in `vendor/elm-repl-worker`..."
    File.withWriter $ \writer -> do
      -- @LAMDERA Resolve an absolute root via Lamdera.Relative rather than chdir'ing the
      -- process-global CWD. This TH runs under GHC's parallel upsweep (-j), where a
      -- withCurrentDirectory here races other TH splices (Develop.StaticFiles) and fails
      -- intermittently ("changeWorkingDirectory: does not exist"). Passing absolute paths
      -- keeps Build.getRootInfo's canonicalizePath CWD-independent.
      root <- Lamdera.Relative.requireDir ("vendor" </> "elm-repl-worker")
      Lamdera.withProjectRoot root $ do
        stuff <- R.getStuff (R.fromFilePath root)
        Task.run $ do
          -- Render the REAL error rather than discarding it. Inlined rather than
          -- factored into a helper: a top-level binding of this module cannot be
          -- used inside its own Template Haskell splice (GHC stage restriction),
          -- so a helper would have to live in another module and be imported.
          details    <- Task.eio (\e -> "details phase:\n\n" ++ Exit.toString (Exit.makeToReport (Exit.MakeBadDetails e))) $ Details.load writer Reporting.silent (R.fromFilePath root) stuff
          artifacts  <- Task.eio (\e -> "build phase:\n\n" ++ Exit.toString (Exit.makeToReport (Exit.MakeCannotBuild e))) $ Build.fromPaths writer Reporting.silent (R.fromFilePath root) stuff details (fmap (root </>) mainPaths)
          javascript <- Task.mapError (\e -> "generate phase:\n\n" ++ Exit.toString (Exit.makeToReport (Exit.MakeBadGenerate e))) $ Generate.dev stuff details artifacts
          return $ LBS.toStrict (B.toLazyByteString javascript)

  compiledCode <-
    case compilerResult of
      Right compiledCode_ -> do
        TH.runIO $ putStrLn " OK"
        return compiledCode_
      Left err ->
        error $
          "\nError in Lamdera.Repl.lamderaRepl, compiler " ++ err ++ "\
          \\n  Try running `lamdera make src/Repl/Worker.elm` directly."

  minifiedCode <- TH.runIO $ do
    isGithubActions <- Lamdera.lookupEnv "GITHUB_ACTIONS"
    let tempFile = "extra" </> "repl-worker.js"
    let distFile = "extra" </> "dist" </> "repl-worker.js"
    case isGithubActions of
      Just "true" -> do
        putStr $ "-- Loading pre-built `" <> distFile <> "`..."
        exists <- Dir.doesFileExist distFile
        if exists
          then do
            putStrLn " OK"
            BS.readFile distFile
          else
            error $
              "\nError in Lamdera.Repl.lamderaRepl: pre-built repl-worker.js not found.\
              \\n  Expected file at: " <> distFile <> "\
              \\n  Run `stack install` locally to build and commit to the repository."
      _ -> do
        putStr $ "-- Minifying `" <> tempFile <> "`..."
        _ <- Ext.Common.requireBinary "esbuild"
        BS.writeFile tempFile compiledCode
        let esbuildCommand = "esbuild " <> tempFile <> " --minify --target=chrome58,firefox57,safari11,edge16 > " <> distFile
        _ <- Ext.Common.bash esbuildCommand
        minifierResult <- Dir.doesFileExist distFile
        if minifierResult
          then do
            putStrLn " OK"
            minifiedCode_ <- BS.readFile distFile
            Dir.removeFile tempFile
            return minifiedCode_
          else
            error $
              "\nError in Lamdera.Repl.lamderaRepl during minification.\
              \\n  Try running `" <> esbuildCommand <> "` directly."

  -- The worker reads the package artifacts `lamdera` writes (Builder.Elm.Details in
  -- vendor/elm-repl-worker names them "artifacts.x.dat" until this replacement),
  -- decoding the compiler's own binary format with Builder.Elm.CompilerArtifacts.
  -- A change to that format (AST.Optimized, Elm.Interface, ...) must be mirrored
  -- there, or the worker falls back to compiling every package itself.
  --
  -- Replaced here and not in the file: extra/dist/repl-worker.js is committed and CI
  -- embeds it as it is, so a version in it is the one of whoever last rebuilt it. The
  -- 1.5.1 release looked for 1.5.0's artifacts that way, and without them the worker
  -- can't build lamdera/codecs, so nothing worked in the REPL.
  let (beforeName, fromName) = BS.breakSubstring "artifacts.x.dat" minifiedCode
  if BS.null fromName
    then
      error
        "\nError in Lamdera.Repl.lamderaRepl: no \"artifacts.x.dat\" in repl-worker.js to replace\
        \\n  with the name of this version's package artifacts.\
        \\n  Run `stack install` locally to rebuild extra/dist/repl-worker.js and commit it."
    else
      Data.FileEmbed.bsToExp $ BS.concat
        [ beforeName
        , TE.encodeUtf8 (T.pack Lamdera.Version.artifacts)
        , BS.drop (BS.length "artifacts.x.dat") fromName
        ]
  )



-- SERVE FILES


serveFiles :: FilePath -> (B.Builder -> S.Snap ()) -> (B.Builder -> S.Snap ()) -> T.Text -> S.Snap ()
serveFiles root jsonResponse error404 path = do
  elmHome <- Lamdera.liftIO $ R.getElmHomePath
  let
    fullpath :: FilePath
    fullpath
      | path == "~/.elm"            = elmHome
      | T.isPrefixOf "~/.elm/" path = elmHome </> T.unpack (T.drop 7 path)
      | otherwise                   = root </> T.unpack path
  -- @LAMDERA only inside the project and ~/.elm, the two the REPL mounts: `root </>` an
  -- absolute path is that path, so /_c//etc/hosts would otherwise read /etc/hosts
  allowed <- Lamdera.liftIO $ LocalOnly.resolveWithin [root, elmHome] fullpath
  exists_ <- Lamdera.liftIO $ maybe (pure False) Dir.doesPathExist allowed
  case (allowed, exists_) of
    (Just resolved, True) -> do
      isDir_ <- Lamdera.liftIO $ Dir.doesDirectoryExist resolved
      if isDir_
        then do
          dir <- Lamdera.liftIO $ serveDir resolved
          jsonResponse $ JE.encode dir
        else do
          S.sendFile resolved
    _ ->
      error404 "path not found"


serveDir :: FilePath -> IO JE.Value
serveDir path = do
  real <- Dir.canonicalizePath path
  dir <- serveDirHelper [] real path
  mTime <- getMTime path
  return $ JE.array [ dir, mTime ]


{- An entry that can't be read is left out: a link to nothing, a directory we may not
open, a file deleted since it was listed. An error here used to lose the whole listing,
and the REPL then took it that there is no project: `import Types` was MODULE NOT FOUND.

`realPath` is where path really is, and `parents` the same for the directories it is in,
to leave out a link back to one of them (or above it), which would never end.
-}
serveDirHelper :: [FilePath] -> FilePath -> FilePath -> IO JE.Value
serveDirHelper parents realPath path = do
  files <- Dir.listDirectory path
  fields <-
    mapM
      (\entry -> do
        let entryPath = path </> entry
        result <- try $ do
          isDir <- Dir.doesDirectoryExist entryPath
          isLink <- Dir.pathIsSymbolicLink entryPath
          real <- if isDir && isLink then Dir.canonicalizePath entryPath else return (realPath </> entry)
          if isDir && isLink && any (real `contains`) (realPath : parents)
            then return Nothing
            else do
              value <-
                if isDir
                  then serveDirHelper (realPath : parents) real entryPath
                  else JE.int . fromInteger <$> Dir.getFileSize entryPath
              mTime <- getMTime entryPath
              return $ Just ( JS.fromChars entry, JE.array [ value, mTime ] )
        case result of
          Right field -> return field
          Left err -> do
            Lamdera.debug $ "REPL: left out " ++ entryPath ++ ": " ++ show (err :: IOException)
            return Nothing
      )
      files
  return $ JE.object (Maybe.catMaybes fields)
  where
    contains dir other =
      FP.splitDirectories dir `List.isPrefixOf` FP.splitDirectories other


getMTime :: FilePath -> IO JE.Value
getMTime path = do
  mtime <- Dir.getModificationTime path
  return $ JE.int $ truncate (P.utcTimeToPOSIXSeconds mtime * 1000)
