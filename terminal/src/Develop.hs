{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Develop
  ( Flags(..)
  , run
  , runWithRoot
  )
  where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans (MonadIO(liftIO))
-- import qualified Control.Monad.Catch
import qualified Control.Exception.Lifted
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Char8 as BS8 -- @LAMDERA
import qualified Data.HashMap.Strict as HashMap
import Data.Monoid ((<>))
import Data.Maybe (isJust) -- @LAMDERA
import qualified Data.NonEmptyList as NE
import qualified System.Directory as Dir
import System.FilePath as FP
import Snap.Core hiding (path)
import Snap.Http.Server
import Snap.Util.FileServe

import qualified String as S

import qualified AST.Prim.Module as Module
import qualified Build
import qualified Elm.Details as Details
import qualified Develop.Generate.Help as Help
import qualified Develop.Generate.Index as Index
import qualified Develop.StaticFiles as StaticFiles
import qualified Generate.Html as Html
import qualified Generate
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified Root as R


import Lamdera
import qualified Lamdera.CLI.Live as Live
import qualified Lamdera.Constrain
import qualified Lamdera.Repl
import qualified Lamdera.CLI.LocalOnly as LocalOnly
import qualified Lamdera.CLI.LiveServe as LiveServe
import qualified Lamdera.ReverseProxy
import qualified Lamdera.Timeline as Timeline
import qualified Lamdera.TypeHash
import qualified Lamdera.PostCompile

import qualified Data.List as List
import Ext.Common (trackedForkIO, whenDebug, stringToText)
import qualified Ext.Filewatch as Filewatch
import qualified Ext.Sentry as Sentry
import qualified Ext.MemoryCache as MemoryCache -- @LAMDERA the lamdera live session
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, writeTVar, TVar)

import StandaloneInstances
import qualified Lamdera.Relative
import qualified Reporting.Exit.Help as Help
import qualified Reporting.Error as Error

-- RUN THE DEV SERVER


data Flags =
  Flags
    { _port :: Maybe Int
    , _bind :: Maybe String -- @LAMDERA lamdera live --bind, see Lamdera.CLI.LocalOnly
    , _open :: Bool
    , _memory :: Bool -- @LAMDERA lamdera live --memory, see Ext.MemoryCache
    , _serve :: Bool -- @LAMDERA lamdera live --serve, see Lamdera.CLI.LiveServe
    , _serveNew :: Bool -- @LAMDERA lamdera live --serve-new: --serve, with a new address
    , _app :: Maybe String -- @LAMDERA the app --serve shares, if not the project's
    }


run :: () -> Flags -> IO ()
run () flags = do
  root <- getProjectRoot "Develop.run"
  Dir.setCurrentDirectory root
  runWithRoot root flags


runWithRoot :: FilePath -> Flags -> IO ()
runWithRoot root (Flags maybePort maybeBind shouldOpenBrowser inMemory serveFlag serveNew appM) =
  do
      Lamdera.setLiveMode True
      let port = maybe 8000 id maybePort
      -- @LAMDERA only this computer unless --bind says otherwise (Snap's default is every interface)
      let bind = maybe "127.0.0.1" id maybeBind
      liftIO $ Lamdera.stdoutSetup
      atomicPutStrLn $ "Go to http://localhost:" ++ show port ++ " to see your project dashboard."
      onlyWhen (not $ LocalOnly.isLoopbackBind bind) $
        atomicPutStrLn $ "Also serving the app on " ++ bind ++ ":" ++ show port ++ " (--bind), reachable from other devices. The REPL, the file tools and the project's own files stay on this computer."

      Lamdera.setProjectRoot root

      onlyWhen (port == 8001) $
        error "Port 8001 is reserved for the Lamdera proxy, please pick another port."

      -- @LAMDERA lamdera live --serve: the app and the CLI login are checked before
      -- anything starts, so a problem with either stops here with what to do
      shareM <-
        if serveFlag || serveNew
          then Just <$> LiveServe.prepare appM serveNew
          else pure Nothing

      liveState <- liftIO $ Live.init
      timeline <- Timeline.init -- @LAMDERA what `lamdera timeline` asks

      sentryCache <- liftIO $ Sentry.init

      -- @LAMDERA keep the build artifacts between rebuilds, on disk as always and as values
      -- in the session (or with --memory only in memory), see Live.startSession
      memory <- Live.startSession root inMemory

      let
        -- @LAMDERA split out of recompile, for the --memory refresh on page load below
        rebuild :: [String] -> IO BS.ByteString
        rebuild events = do
            debug_ $ "🛫  recompile triggered by: " ++ show events
            Live.memorySourcesChanged memory events -- @LAMDERA what the watcher saw, see Ext.MemoryCache SOURCES
            harness <- Live.prepareLocalDev root
            onlyWhen inMemory $ Live.memorySourcesChanged memory =<< Live.localDevFiles root -- @LAMDERA and what prepareLocalDev may have written
            let
              typesRootChanged = events & filter (\event ->
                     stringContains "src/Types.elm" event
                  || stringContains "src/Bridge.elm" event
                ) & length & (\v -> v > 0)
            onlyWhen typesRootChanged Lamdera.Constrain.resetTypeLocations
            Live.timedRebuild memory $ Live.withMemoryReset memory $ compileToBuilder harness

        recompile :: [String] -> IO ()
        recompile events = do
          -- Fork a recompile+cache update
          -- @LAMDERA with a live session: no forced major GC (see Ext.Sentry), and the output
          -- is taken before the clients are told, so a hot patch asked for next waits for it
          case memory of
            Just _ -> Sentry.updateJsOutputNow sentryCache (rebuild events)
            Nothing -> Sentry.asyncUpdateJsOutputWith True sentryCache (rebuild events)
          -- Simultaneously tell all clients to refresh. All those HTTP
          -- requests will open but block on the cache mVar, and then release
          -- immediately when compilation is finished, effectively "pushing"
          -- the result to waiting browsers without paying the TCP+HTTP cost again
          Live.refreshClients liveState

      -- Warm the cache
      recompile []

      -- @LAMDERA a change to stylesheets only is swapped in place in the browser, without
      -- a recompile or a page reload, see Live.stylesheetOnlyChange
      canonicalRoot <- Dir.canonicalizePath root
      let
        onFilesChanged :: [String] -> IO ()
        onFilesChanged events = do
          changes <- mapM (\event -> (,) event <$> Dir.doesPathExist event) events
          case Live.stylesheetOnlyChange [root, canonicalRoot] changes of
            Just paths -> Live.reloadStylesheets liveState paths
            Nothing -> do
              recompile events
              let stylesheets = Live.changedStylesheets [root, canonicalRoot] changes
              onlyWhen (not (null stylesheets)) $ Live.reloadStylesheets liveState stylesheets

      Filewatch.watch root onFilesChanged

      -- @LAMDERA with --memory, look at the kept sources on disk every few seconds, for
      -- edits the watcher did not report
      Live.startSourceReconcile memory recompile

      let
        -- @LAMDERA with --memory, loading the page looks at the kept sources on disk first,
        -- and rebuilds before serving if any changed: a reload in the browser always shows
        -- what is on disk
        serveApp :: FilePath -> Snap ()
        serveApp path = do
          -- (only for the page itself: public files come through here too)
          onlyWhen (takeExtension path == ".elm") $
            liftIO $ Live.reconcileSources memory $ \changed -> do
              Sentry.updateJsOutputNow sentryCache (rebuild changed)
              Live.refreshClients liveState
          serveElm sentryCache path

      whenDebug $ do
        -- Watch LocalDev changes when in Debug mode to assist with development
        let override = Lamdera.Relative.compilerPath </> "extra/LocalDev"
        onlyWhen_ (doesDirectoryExist override) $ do
          Filewatch.watchFile override recompile

      Lamdera.ReverseProxy.start

      onlyWhen shouldOpenBrowser $ systemOpenPath $ stringToText $ "http://localhost:" ++ show port

      -- @LAMDERA lamdera live --serve: share this server at https://<app>-<random>.lamdera.dev
      -- through the tunnel, which forwards each request to this server (see Lamdera.CLI.LiveServe)
      let withShare io =
            case shareM of
              Just share -> LiveServe.withTunnel share (LiveServe.localTarget bind port) io
              Nothing -> io

      Live.withMemoryFlush root memory $
       Live.withEnd liveState $
       withShare $
       httpServe (config bind port) $ gcatchlog "general" $
        -- @LAMDERA /_c, /_x/* and /_w not for a page on another site, and /_w only by a local
        -- name unless the app is shared, see Lamdera.CLI.LocalOnly
        LocalOnly.forbidCrossSite (isJust shareM || isJust maybeBind)
        -- @LAMDERA /_c and /_x/* only for this computer, see Lamdera.CLI.LocalOnly
        <|> LocalOnly.forbidRemoteDevTools
        -- @LAMDERA the dev tools only for the methods they take, see Live.requireMethods
        <|> Live.requireMethods
        -- @LAMDERA and no dotfiles for anyone else (a --serve visitor, a device through --bind)
        <|> LocalOnly.forbidRemoteDotfiles
        <|>
        -- Add /public/* as if it were /* to mirror production, but still render .elm files as an Elm app first
        Live.serveLamderaPublicFiles root serveApp
        -- @LAMDERA the project's files at their own path only for this computer: anyone else
        -- gets what the app needs (public/, the app, its sockets and RPCs), as in production
        <|> LocalOnly.localOnly (serveFiles root sentryCache)
        -- @WARNING, `serveDirectoryWith` implicitly uses Dir.getCurrentDirectory. We can't change '.' to `root` as it freaks out
        -- with the fully qualified path. And we can't use `System.Filepath.makeRelative` because it refuses to introduce `../`.
        -- So if the user has accidentally run `lamdera live` in a subfolder of their project root, this next line is relying on the
        -- `Dir.setCurrentDirectory root` at the top of this file to have worked correctly – which it seems it doesn't always do.
        <|> LocalOnly.localOnly (serveDirectoryWith directoryConfig ".")
        <|> Live.serveWebsocket root timeline liveState
        <|> route [ ("_r/:endpoint", method POST $ Live.serveRpc liveState port) ] -- POST only, like production
        <|> route [ ("_patch", servePatch sentryCache memory) ] -- @LAMDERA live session hot patches, see Lamdera.HotPatch
        <|> route [ ("_c", Lamdera.Repl.serve root Live.jsonResponse Live.error404) ]
        <|> Live.serveTimeline timeline root port (Sentry.getJsOutputIfBuilt sentryCache) liveState -- @LAMDERA only this computer, like all of /_x
        <|> Live.openEditorHandler root
        <|> Live.serveExperimental root
        <|> Live.serveBem liveState
        <|> serveAssets -- Compiler packaged static files
        <|> Live.serveUnmatchedUrlsToIndex root serveApp -- Everything else without extensions goes to Lamdera.Live harness
        <|> error404 -- Will get hit for any non-matching extensioned paths i.e. /hello.blah


-- Try narrow down source of exceptions with generalised error catch
gcatchlog :: String -> Snap () -> Snap ()
gcatchlog tag snap =
  snap `Control.Exception.Lifted.catch` (\(e :: Control.Exception.Lifted.SomeException) -> do
    liftIO $ atomicPutStrLn $ "🚨  gcatchlog: " ++ show e
    pure ()
  )
  -- where
  --   bar = throwIO FooException

  -- snap `Control.Exception.Lifted.catch` (\e ->
  --   pure ()
  -- )



config :: String -> Int -> Config Snap a
config bind port =
  setVerbose True $ setPort port $ setBind (BS8.pack bind) $ -- @LAMDERA
    -- setAccessLog ConfigNoLog $ setErrorLog ConfigNoLog $ defaultConfig
    -- Unsure why errors aren't logged in original impl, exceptions get eaten otherwise...
    setAccessLog (ConfigIoLog Live.logger) $ setErrorLog (ConfigIoLog Live.logger) $ defaultConfig


-- INDEX


directoryConfig :: MonadSnap m => DirectoryConfig m
directoryConfig =
  fancyDirectoryConfig
    { indexFiles = []
    , indexGenerator = \pwd ->
        do  Live.passOnIndex pwd
            modifyResponse $ setContentType "text/html;charset=utf-8"
            writeBuilder =<< liftIO (Index.generate pwd)
    }



-- NOT FOUND


error404 :: Snap ()
error404 =
  do  modifyResponse $ setResponseStatus 404 "Not Found"
      modifyResponse $ setContentType "text/html;charset=utf-8"
      writeBuilder $ Help.makePageHtml (Module.fromString [S.ascii|NotFound|]) Nothing



-- SERVE FILES


serveFiles :: FilePath -> Sentry.Cache -> Snap ()
serveFiles root sentryCache =
  do  path <- getSafePath
      -- @LAMDERA Ensure we don't serve anything in /public/*, as we want to serve those via `/*` to mirror production
      guard (not $ "public" `List.isPrefixOf` path)
      guard =<< liftIO (Dir.doesFileExist (root </> path))
      serveElm_ root path <|> (Live.revalidate >> serveFilePretty (root </> path))



-- SERVE FILES + CODE HIGHLIGHTING


serveFilePretty :: FilePath -> Snap ()
serveFilePretty path =
  let
    possibleExtensions =
      getSubExts (takeExtensions path)
  in
    case mconcat (map lookupMimeType possibleExtensions) of
      Nothing ->
        serveCode path

      Just mimeType ->
        serveFileAs mimeType path


getSubExts :: String -> [String]
getSubExts fullExtension =
  if null fullExtension then
    []
  else
    fullExtension : getSubExts (takeExtensions (drop 1 fullExtension))


serveCode :: String -> Snap ()
serveCode path =
  do  code <- liftIO (BS.readFile path)
      modifyResponse (setContentType "text/html")
      writeBuilder $
        Help.makeCodeHtml ('~' : '/' : path) (B.byteString code)



-- @LAMDERA /_patch?from=<build>, see Lamdera.HotPatch. Waits for a rebuild in progress.
servePatch :: Sentry.Cache -> Maybe MemoryCache.Store -> Snap ()
servePatch sentryCache memory =
  do  from <- getQueryParam "from"
      _ <- liftIO $ Sentry.getJsOutput sentryCache
      patch <-
        case fmap (reads . BS8.unpack) from of
          Just [(version, "")] -> liftIO $ Live.hotPatch memory version
          _ -> pure "full no build given"
      modifyResponse (setContentType "text/javascript" . setHeader "Cache-Control" "no-store")
      writeBS patch



-- SERVE ELM

serveElm :: Sentry.Cache -> FilePath -> Snap ()
serveElm sentryCache path =
  do  guard (takeExtension path == ".elm")
      modifyResponse (setContentType "text/html")
      js <- liftIO $ Sentry.getJsOutput sentryCache
      Timeline.writePage js -- @LAMDERA


compileToBuilder :: FilePath -> IO BS.ByteString
compileToBuilder path =
  do
      result <- compile path

      pure $
        BSL.toStrict $
          B.toLazyByteString $
            case result of
                Right builder ->
                  builder

                Left exit -> do
                  -- @LAMDERA because we do AST injection, sometimes we might get
                  -- an error that actually cannot be displayed, i.e, the reactorToReport
                  -- function itself throws an exception, mainly due to use of unsafe
                  -- functions like Prelude.last and invariants that for some reason haven't
                  -- held with our generated code (usually related to subsequent type inference)
                  -- We print out a less-processed version here in debug mode to aid with
                  -- debugging in these scenarios, as the browser will just get zero bytes
                  -- debugPass "serveElm error" (Exit.reactorToReport exit) (pure ())
                  Help.makePageHtml "Errors" $ Just $
                    Exit.toJson $ relativeErrorFilePaths $ Exit.reactorToReport exit


relativeErrorFilePaths :: Help.Report -> Help.Report
relativeErrorFilePaths report =
  case report of
    Help.CompilerReport root e es ->
      Help.CompilerReport root (relativeErrorFilePath (R.toFilePath root) e) (fmap (relativeErrorFilePath (R.toFilePath root)) es)

    Help.Report {} ->
      report


relativeErrorFilePath :: FilePath -> Error.Module -> Error.Module
relativeErrorFilePath root (Error.Module name absolutePath modificationTime source error) =
  Error.Module name (FP.makeRelative root absolutePath) modificationTime source error


serveElm_ :: FilePath -> FilePath -> Snap ()
serveElm_ root path =
  do  guard (takeExtension path == ".elm")
      modifyResponse (setContentType "text/html")
      liftIO $ atomicPutStrLn $ "⛑  manually compiling: " <> path

      result <- liftIO $ compile (root </> path)
      case result of
        Right builder ->
          writeBuilder builder

        Left exit -> do
          -- @LAMDERA because we do AST injection, sometimes we might get
          -- an error that actually cannot be displayed, i.e, the reactorToReport
          -- function itself throws an exception, mainly due to use of unsafe
          -- functions like Prelude.last and invariants that for some reason haven't
          -- held with our generated code (usually related to subsequent type inference)
          -- We print out a less-processed version here in debug mode to aid with
          -- debugging in these scenarios, as the browser will just get zero bytes
          debugPass "serveElm error" (Exit.reactorToReport exit) (pure ())
          writeBuilder $ Help.makePageHtml (Module.fromString [S.ascii|Errors|]) $ Just $
            Exit.toJson $ Exit.reactorToReport exit


compile :: FilePath -> IO (Either Exit.Reactor B.Builder)
compile path =
  do  maybeRoot <- R.findRootHelp $ FP.splitDirectories $ FP.takeDirectory path
      case maybeRoot of
        Nothing ->
          return $ Left $ Exit.ReactorNoOutline

        Just root ->
          R.withRootLock root $ \writer stuff ->
          Task.run $
            -- @LAMDERA Live.phase times each step for LAMDERA_LIVE_TIMING
            do  details <- Live.phase "details" $ Task.eio Exit.ReactorBadDetails $ Details.load writer Reporting.silent root stuff
                artifacts <- Live.phase "build" $ Task.eio Exit.ReactorBadBuild $ Build.fromPaths writer Reporting.silent root stuff details (NE.List path [])
                Task.io $ Live.reportFresh artifacts -- @LAMDERA LAMDERA_LIVE_TIMING

                Live.phase "postcompile" $ Lamdera.PostCompile.check details artifacts Exit.ReactorBadBuild
                -- @LAMDERA with a live session, hash from this build's interfaces, not a second build of src/Types.elm
                memory <- Task.io $ MemoryCache.forStuff stuff
                fresh <- Task.io $ maybe (pure Nothing) Details.fromMemory memory
                Live.phase "typehash" $
                  case fresh of
                    Just builtDetails -> Lamdera.TypeHash.buildCheckHashesFrom builtDetails artifacts
                    Nothing -> Lamdera.TypeHash.buildCheckHashes artifacts

                javascript <- Live.phase "objects" $ Task.mapError Exit.ReactorBadGenerate $ Generate.dev stuff details artifacts
                let (NE.List name _) = Build.getRootNames artifacts
                -- @LAMDERA with a live session the page knows which build it runs, for hot patches
                version <- Task.io $ maybe (pure mempty) Live.jsVersionMarker memory
                return $ Html.sandwich (R.toFilePath root) name (javascript <> version)



-- SERVE STATIC ASSETS


serveAssets :: Snap ()
serveAssets =
  do  path <- getSafePath
      case StaticFiles.lookup path of
        Nothing ->
          pass

        Just (content, mimeType) ->
          do  modifyResponse (setContentType (mimeType <> ";charset=utf-8"))
              writeBS content



-- MIME TYPES


lookupMimeType :: FilePath -> Maybe BS.ByteString
lookupMimeType ext =
  HashMap.lookup ext mimeTypeDict


(==>) :: a -> b -> (a,b)
(==>) a b =
  (a, b)


mimeTypeDict :: HashMap.HashMap FilePath BS.ByteString
mimeTypeDict =
  HashMap.fromList
    [ ".asc"     ==> "text/plain"
    , ".asf"     ==> "video/x-ms-asf"
    , ".asx"     ==> "video/x-ms-asf"
    , ".avi"     ==> "video/x-msvideo"
    , ".bz2"     ==> "application/x-bzip"
    , ".css"     ==> "text/css"
    , ".dtd"     ==> "text/xml"
    , ".dvi"     ==> "application/x-dvi"
    , ".gif"     ==> "image/gif"
    , ".gz"      ==> "application/x-gzip"
    , ".htm"     ==> "text/html"
    , ".html"    ==> "text/html"
    , ".ico"     ==> "image/x-icon"
    , ".jpeg"    ==> "image/jpeg"
    , ".jpg"     ==> "image/jpeg"
    , ".js"      ==> "text/javascript"
    , ".json"    ==> "application/json"
    , ".m3u"     ==> "audio/x-mpegurl"
    , ".mov"     ==> "video/quicktime"
    , ".mp3"     ==> "audio/mpeg"
    , ".mp4"     ==> "video/mp4"
    , ".mpeg"    ==> "video/mpeg"
    , ".mpg"     ==> "video/mpeg"
    , ".ogg"     ==> "application/ogg"
    , ".otf"     ==> "font/otf"
    , ".pac"     ==> "application/x-ns-proxy-autoconfig"
    , ".pdf"     ==> "application/pdf"
    , ".png"     ==> "image/png"
    , ".qt"      ==> "video/quicktime"
    , ".sfnt"    ==> "font/sfnt"
    , ".sig"     ==> "application/pgp-signature"
    , ".spl"     ==> "application/futuresplash"
    , ".svg"     ==> "image/svg+xml"
    , ".swf"     ==> "application/x-shockwave-flash"
    , ".tar"     ==> "application/x-tar"
    , ".tar.bz2" ==> "application/x-bzip-compressed-tar"
    , ".tar.gz"  ==> "application/x-tgz"
    , ".tbz"     ==> "application/x-bzip-compressed-tar"
    , ".text"    ==> "text/plain"
    , ".tgz"     ==> "application/x-tgz"
    , ".ttf"     ==> "font/ttf"
    , ".txt"     ==> "text/plain"
    , ".wav"     ==> "audio/x-wav"
    , ".wax"     ==> "audio/x-ms-wax"
    , ".webm"    ==> "video/webm"
    , ".webp"    ==> "image/webp"
    , ".wma"     ==> "audio/x-ms-wma"
    , ".wmv"     ==> "video/x-ms-wmv"
    , ".woff"    ==> "font/woff"
    , ".woff2"   ==> "font/woff2"
    , ".xbm"     ==> "image/x-xbitmap"
    , ".xml"     ==> "text/xml"
    , ".xpm"     ==> "image/x-xpixmap"
    , ".xwd"     ==> "image/x-xwindowdump"
    , ".zip"     ==> "application/zip"
    ]
