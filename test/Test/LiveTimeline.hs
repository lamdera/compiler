{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.LiveTimeline where

{-| `lamdera timeline`:

- extra/timeline.js under node, with an app compiled with the harness of `lamdera live`: see
  test/timeline/harness.js
- the endpoint of `lamdera live`, over HTTP, with pages on its socket that answer what a test says
- what the command asks it for
-}

import BroadcastChan (newBroadcastChan)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, check, newTVarIO, readTVar)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.NonEmptyList as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (statusCode)
import qualified Network.Socket as NS
import qualified Network.WebSockets as WS
import qualified Snap.Core
import qualified Snap.Http.Server as Server
import System.Exit (ExitCode(..))
import System.FilePath ((</>))

import EasyTest
import Lamdera
import Test.ElmHome (seedElmHome)
import Test.Helpers
import Test.LiveServe (guarded, sendRequest)

import qualified Build
import qualified Elm.Details as Details
import qualified Ext.Common
import qualified Generate
import qualified Lamdera.CLI
import qualified Lamdera.CLI.Live
import qualified Lamdera.CLI.Timeline as CLI
import qualified Lamdera.Relative
import qualified Lamdera.Timeline as Timeline
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified Root as R
import qualified SocketServer
import qualified Terminal.Chomp as Chomp


suite :: Test ()
suite =
  tests
    [ scope "the script in the page" script
    , scope "only for this computer" onlyLocal
    , scope "names of page loads" runNames
    , scope "pages" pages
    , scope "arguments" arguments
    , scope "requests" requests
    , scope "an app under node" $ requireBinaryOnPath "node" underNode
    ]



-- THE SERVER'S SIDE


script :: Test ()
script = do
  let
    appJs = BS.replicate 300000 120
    before = "<script>\n// lamdera-elm-js-start\n" <> appJs <> "\n// lamdera-elm-js-end"
    after = "\nlive()</script>"
    served host page = (\(_, _, body) -> body) <$> sendRequest (Timeline.writePage page) Snap.Core.GET "/" [("Host", host)]
  page <- served "localhost:8000" (before <> after)
  -- after the app's JS, which live.js cuts out by those comments, and before live.js
  expect (before `BS.isPrefixOf` page)
  expect (after `BS.isSuffixOf` page)
  expect ("window.__lamdera_timeline_page" `BS.isInfixOf` page)
  -- in a <script>
  expect (not ("</script" `BS.isInfixOf` Timeline.timelineJs))
  -- a visitor of --serve, and the page of a compile error, which has no app
  expectEqual (before <> after) =<< served "app-1234.lamdera.dev" (before <> after)
  expectEqual "<body>errors</body>" =<< served "localhost:8000" "<body>errors</body>"


onlyLocal :: Test ()
onlyLocal = do
  ran <- io $ newIORef []
  let status method host = (\(code, _, _) -> code) <$> sendRequest (guarded True ran) method "/_x/timeline" [("Host", host)]
  expectEqual [200, 405, 403] =<< sequence
    [ status Snap.Core.POST "localhost:8000", status Snap.Core.GET "localhost:8000", status Snap.Core.POST "app-1234.lamdera.dev" ]

  expect (Timeline.isAnswer "{\"t\":\"tla\",\"q\":3,\"a\":{}}")
  expect (Timeline.isAnswer "{\"t\":\"tlrun\",\"n\":\"a\",\"k\":\"00\"}")
  expect (not (Timeline.isAnswer "{\"t\":\"tl\",\"k\":\"00\",\"q\":3,\"r\":{}}"))
  -- a visitor of --serve has no part in it, also when the backend runs in its page
  expect (Lamdera.CLI.Live.allowedFromClient False False "{\"t\":\"tla\",\"q\":3,\"a\":{}}")
  expect (not (Lamdera.CLI.Live.allowedFromClient True True "{\"t\":\"tla\",\"q\":3,\"a\":{}}"))
  expect (not (Lamdera.CLI.Live.allowedFromClient True True "{\"t\":\"tlrun\",\"n\":\"a\",\"k\":\"00\"}"))

  (setup, list) <- io $ withLive $ \live -> do
    _ <- _open live (answersAs "a")
    (,) <$> _visitorSetup live <*> _ask live "{\"cmd\":\"list\"}"
  -- it is not told a name, without which its page does not record, and is not asked
  expectEqual ["c", "l", "t"] (fmap Key.toText (KeyMap.keys setup))
  expectEqual (200, "a1") list


runNames :: Test ()
runNames = do
  expectEqual "a" (Timeline.nextRun [])
  expectEqual "b" (Timeline.nextRun ["a"])
  -- one that went away is not given again: its events must not be mistaken for others
  expectEqual "d" (Timeline.nextRun ["c", "a"])
  expectEqual "aa" (Timeline.nextRun ["z", "b"])
  expectEqual "ab" (Timeline.nextRun ["z", "aa"])
  expectEqual "ba" (Timeline.nextRun ["az"])
  expectEqual "aaa" (Timeline.nextRun ["zz"])


{-| A page with one event, or these, that runs the backend when it is a. -}
answersAs :: T.Text -> Aeson.Object -> Maybe T.Text
answersAs run =
  answersWith run [ (1, run <> "1") ]


answersWith :: T.Text -> [(Int, T.Text)] -> Aeson.Object -> Maybe T.Text
answersWith run rows query =
  Just $ case field "cmd" query of
    "list" ->
      "{\"rows\":[" <> T.intercalate "," [ "{\"at\":" <> T.pack (show at) <> ",\"text\":\"" <> text <> "\"}" | (at, text) <- rows ]
        <> "],\"run\":{\"run\":\"" <> run <> "\",\"since\":\"23:01:02.120\",\"backend\":" <> (if run == "a" then "true" else "false") <> ",\"oldest\":1}}"
    "at" -> "{\"at\":5}"
    cmd -> "{\"text\":\"" <> cmd <> " in " <> run <> "\"}"


field :: Key.Key -> Aeson.Object -> T.Text
field name query =
  case KeyMap.lookup name query of
    Just (Aeson.String text) -> text
    _ -> ""


pages :: Test ()
pages =
  tests
    [ scope "several, by time" $ do
        -- and those of the same time in the order of their page
        (all_, last_, one) <- io $ withLive $ \live -> do
          _ <- _open live (answersWith "a" [ (1, "a1"), (3, "a2"), (3, "a3") ])
          _ <- _open live (answersWith "b" [ (2, "b1"), (3, "b2") ])
          (,,) <$> _ask live "{\"cmd\":\"list\"}" <*> _ask live "{\"cmd\":\"list\",\"limit\":2}" <*> _ask live "{\"cmd\":\"list\",\"run\":\"b\",\"limit\":1}"
        expectEqual (200, "open: a since 23:01:02 (runs the backend), b since 23:01:02\na1\nb1\na2\na3\nb2") all_
        expectEqual (200, "open: a since 23:01:02 (runs the backend), b since 23:01:02\na3\nb2") last_
        expectEqual (200, "open: b since 23:01:02\nb2") one
    , scope "the one that is meant" $ do
        (model, ofB, shown, times) <- io $ withLive $ \live -> do
          let sayTime run query = if KeyMap.member "sinceAt" query then Just ("{\"error\":\"" <> T.pack (show (KeyMap.lookup "sinceAt" query)) <> "\"}") else answersAs run query
          _ <- _open live (sayTime "a")
          _ <- _open live (sayTime "b")
          (,,,) <$> _ask live "{\"cmd\":\"model\"}" <*> _ask live "{\"cmd\":\"model\",\"run\":\"b\"}"
            <*> _ask live "{\"cmd\":\"show\",\"id\":\"b1\"}" <*> _ask live "{\"cmd\":\"list\",\"since\":\"a1\"}"
        -- without one, that of the backend
        expectEqual (200, "model in a") model
        expectEqual (200, "model in b") ofB
        expectEqual (200, "show in b") shown
        -- the others know an event by its time
        expectEqual (400, "Just (Number 5.0)\nJust (Number 5.0)") times
    , scope "one that fails" $ do
        -- the others are listed, but it is not a list of all: the command exits with 1
        (failed, left) <- io $ withLive $ \live -> do
          _ <- _open live (answersAs "a")
          close <- _open live (const (Just "{\"error\":\"no update for set\"}"))
          failed <- _ask live "{\"cmd\":\"list\"}"
          close
          leave <- _open live (const Nothing)
          _ <- forkIO $ threadDelay 300000 >> leave
          (,) failed <$> _ask live "{\"cmd\":\"list\"}"
        expectEqual (400, "open: a since 23:01:02 (runs the backend)\na1\nno update for set") failed
        expectEqual (400, "open: a since 23:01:02 (runs the backend); gone with their pages: b\na1\nThe page of run c was reloaded or closed just now: ask again.") left
    , scope "one that does not answer, and one that leaves" $ do
        (silent, left) <- io $ withLive $ \live -> do
          _ <- _open live (const Nothing)
          silent <- _ask live "{\"cmd\":\"model\"}" -- takes ten seconds
          close <- _open live (const Nothing)
          _ <- forkIO $ threadDelay 300000 >> close
          (,) silent <$> _ask live "{\"cmd\":\"show\",\"id\":\"b1\"}"
        expectEqual (400, "The page of run a did not answer: is it busy, does it show a dialog, or did its tab go to another address?") silent
        expectEqual (400, "The page of run b was reloaded or closed just now: ask again.") left
    , scope "one that was reloaded" $ do
        (before, list, shown, never) <- io $ withLive $ \live -> do
          close <- _open live (answersAs "a")
          before <- _ask live "{\"cmd\":\"list\"}"
          close
          _ <- _open live (answersAs "b")
          (,,,) before <$> _ask live "{\"cmd\":\"list\"}" <*> _ask live "{\"cmd\":\"show\",\"id\":\"a1\"}" <*> _ask live "{\"cmd\":\"list\",\"run\":\"c\"}"
        expectEqual (200, "a1") before
        expectEqual (200, "open: b since 23:01:02; gone with their pages: a\nb1") list
        expectEqual (400, "a1 went with its page, which was reloaded or closed. Open now: b (see `lamdera timeline`).") shown
        expectEqual (400, "c is not in any page that is open. Open now: b (see `lamdera timeline`).") never
    , scope "with code that is not the last" $ do
        (closed, answers, wrong) <- io $ withLive $ \live -> do
          let
            list = _ask live "{\"cmd\":\"list\"}"
            during page = writeIORef (_built live) page >> list
          none <- list
          noneBroken <- during (Just "errors")
          _ <- _open live (answersAs "a")
          asked <- mapM during [ Nothing, Just "errors", Just (builtPage 1), Just (builtPage 2) ]
          (,,) none (noneBroken : asked) <$> _ask live "{\"cmd\":\"show\",\"id\":\"z1\"}"
        let
          isOld why = "This is of the code from before the last edit: " <> why <> ".\n"
          old why = (200, isOld why <> "a1")
        expectEqual (400, "No page of the app is open, so nothing runs") (fmap (T.takeWhile (/= ':')) closed)
        expectEqual
          [ (400, "No page of the app is open: " <> doesNotCompile <> ".")
          , old "the app is being compiled"
          , old doesNotCompile
          , (200, "a1")
          , old "the page has yet to load the new build"
          ]
          answers
        expectEqual (400, True) (fmap (isOld "the page has yet to load the new build" `T.isPrefixOf`) wrong)
    , scope "of another project" $ do
        (status, text) <- io $ withLive $ \live -> _ask live "{\"cmd\":\"list\",\"root\":\"/elsewhere\"}"
        expectEqual (400, True) (status, " is of another project: " `T.isInfixOf` text)
    ]
  where
    doesNotCompile = "the app does not compile (`lamdera make src/Frontend.elm src/Backend.elm --output=/dev/null` shows why)"


builtPage :: Int -> BS.ByteString
builtPage version =
  "\n;this.__lamderaJsVersion = " <> TE.encodeUtf8 (T.pack (show version)) <> ";\n\n// lamdera-elm-js-end\n"


data LiveServer =
  LiveServer
    { _ask :: BSL.ByteString -> IO (Int, T.Text) -- a command
    , _open :: (Aeson.Object -> Maybe T.Text) -> IO (IO ()) -- a page that answers this, or nothing, and what closes it
    , _visitorSetup :: IO Aeson.Object -- the first message to a page that is not on this computer
    , _built :: IORef (Maybe BS.ByteString) -- the page that lamdera live serves
    }


withLive :: (LiveServer -> IO a) -> IO a
withLive go = do
  port <- bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \s ->
    NS.bind s (NS.SockAddrInet 0 loopback) >> NS.socketPort s
  mClients <- SocketServer.clientsInit
  mLeader <- SocketServer.leaderInit
  mChan <- newBroadcastChan
  beState <- newTVarIO "{}"
  timeline <- Timeline.init
  built <- newIORef (Just (builtPage 1))
  manager <- HTTP.newManager HTTP.defaultManagerSettings
  let
    liveState = (mClients, mLeader, mChan, beState)
    config =
      Server.setPort (fromIntegral port) $ Server.setBind "127.0.0.1" $ Server.setVerbose False $
        Server.setAccessLog Server.ConfigNoLog $ Server.setErrorLog Server.ConfigNoLog mempty

    ask query = do
      request <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> "/_x/timeline")
      response <- HTTP.httpLbs request { HTTP.method = "POST", HTTP.requestBody = HTTP.RequestBodyLBS query } manager
      pure (statusCode (HTTP.responseStatus response), TE.decodeUtf8 (BSL.toStrict (HTTP.responseBody response)))

    socketAs :: String -> (WS.Connection -> IO a) -> IO a
    socketAs host app =
      bracket (NS.socket NS.AF_INET NS.Stream NS.defaultProtocol) NS.close $ \s -> do
        NS.connect s (NS.SockAddrInet port loopback)
        WS.runClientWithSocket s host "/_w" WS.defaultConnectionOptions [] app

    receive socket = maybe mempty id . Aeson.decode <$> WS.receiveData socket :: IO Aeson.Object
    setup socket = receive socket >>= \message -> if field "t" message == "s" then pure message else setup socket

    open answer = do
      ready <- newEmptyMVar
      thread <- forkIO $ quietly $ socketAs "localhost" $ \socket -> do
        name <- field "n" <$> setup socket
        WS.sendTextData socket ("{\"t\":\"tlrun\",\"n\":\"" <> name <> "\",\"k\":\"key of " <> name <> "\",\"v\":1}")
        putMVar ready ()
        forever $ do
          message <- receive socket
          case (KeyMap.lookup "q" message, KeyMap.lookup "r" message) of
            (Just question, Just (Aeson.Object query)) | field "k" message == "key of " <> name, Just text <- answer query ->
              WS.sendTextData socket ("{\"t\":\"tla\",\"q\":" <> TE.decodeUtf8 (BSL.toStrict (Aeson.encode question)) <> ",\"a\":" <> text <> "}")
            _ -> pure ()
      takeMVar ready
      threadDelay 100000 -- for the server to have read it
      count <- length <$> atomically (readTVar mClients)
      pure $ do
        killThread thread
        atomically $ readTVar mClients >>= check . (< count) . length

    listening tries = do
      result <- try (ask "")
      case result of
        Left (_ :: SomeException) | tries > (0 :: Int) -> threadDelay 20000 >> listening (tries - 1)
        _ -> pure ()

  server <- forkIO $ quietly $ Server.httpServe config $
    Lamdera.CLI.Live.serveWebsocket "." timeline liveState <|> Lamdera.CLI.Live.serveTimeline timeline "." (fromIntegral port) (readIORef built) liveState
  (listening 250 >> go (LiveServer ask open (socketAs "app-1234.lamdera.dev" setup) built)) `finally` killThread server
  where
    loopback = NS.tupleToHostAddress (127, 0, 0, 1)

    quietly :: IO () -> IO ()
    quietly action = either (\(_ :: SomeException) -> ()) id <$> try action



-- THE COMMAND


noFlags :: CLI.Flags
noFlags =
  CLI.Flags False Nothing Nothing Nothing Nothing Nothing Nothing Nothing


arguments :: Test ()
arguments = do
  let
    parse strings = either (const Nothing) Just (snd (Chomp.chomp Nothing strings Lamdera.CLI.timelineArgs Lamdera.CLI.timelineFlags))
    is args strings = expectEqual (Just (args, noFlags)) (parse strings)
  is CLI.List []
  is CLI.List ["list"]
  is (CLI.Show "a12") ["show", "a12"]
  is (CLI.Model Nothing Nothing) ["model"]
  is (CLI.Model (Just "a12") Nothing) ["model", "a12"]
  is (CLI.Model Nothing (Just "be.todos[Id 1]")) ["model", "be.todos[Id 1]"]
  is (CLI.Model (Just "a12") (Just "fe")) ["model", "a12", "fe"]

  expectEqual (Just (CLI.List, noFlags { CLI._since = Just "a12", CLI._msg = Just "Todo", CLI._limit = Just 5, CLI._port = Just 8123 }))
    (parse ["--since", "a12", "--msg=Todo", "--limit", "5", "--port", "8123"])

  expectEqual Nothing (parse ["show"])
  expectEqual Nothing (parse ["show", "12"])
  expectEqual Nothing (parse ["model", "todos"])
  expectEqual Nothing (parse ["model", "a12", "todos"])
  expectEqual Nothing (parse ["--kind", "FrontendMsg"])
  expectEqual Nothing (parse ["follow"])


requests :: Test ()
requests = do
  let
    asks args flags expected =
      expectEqual (Aeson.decode expected :: Maybe Aeson.Value) (Just (Aeson.object [ (Key.fromText name, value) | (name, value) <- CLI.toRequest args flags ]))
  asks CLI.List noFlags "{\"cmd\":\"list\",\"limit\":30}"
  asks CLI.List (noFlags { CLI._since = Just "a1", CLI._kind = Just "backend", CLI._limit = Just 3, CLI._run = Just "a", CLI._not = Just "Tick,Got" })
    "{\"cmd\":\"list\",\"since\":\"a1\",\"kind\":\"backend\",\"limit\":3,\"run\":\"a\",\"not\":\"Tick,Got\"}"
  asks (CLI.Show "a1") noFlags "{\"cmd\":\"show\",\"id\":\"a1\"}"
  asks (CLI.Model (Just "a1") (Just "be")) (noFlags { CLI._full = True }) "{\"cmd\":\"model\",\"id\":\"a1\",\"path\":\"be\",\"full\":true}"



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
