{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE TemplateHaskell #-}

module Lamdera.Timeline
  ( State
  , init
  , joined
  , received
  , isAnswer
  , serve
  , header
  , headlessChrome
  , writePage
  -- for the tests
  , nextRun
  , timelineJs
  ) where

{- The `lamdera live` side of `lamdera timeline` (the command is Lamdera.CLI.Timeline).

What happened in the app is known to the pages it ran in, and only there: they keep it as
references to their Elm values (extra/timeline.js), which costs nothing until someone
looks. So this keeps no events. It names the pages, passes a question on to them, and puts
their answers together:

  lamdera timeline  --  POST /_x/timeline {"cmd": "list", ...}  -->  lamdera live
  lamdera live      --  /_w {"t":"tl","k":"<key>","q":7,"r":{}} -->  the pages it is about
  a page            --  /_w {"t":"tla","q":7,"a":{}}            -->  lamdera live

The key is the page's own: it made it, and told only us, with its name and the build it runs
({"t":"tlrun","n":"a","k":"<key>","v":3}). What a client sends over /_w can end up at all the
others, so without it a `--serve` visitor could ask.

Only for this computer: /_x/* is refused to anyone else (Lamdera.CLI.LocalOnly), and a page
that is not on this computer (a `--serve` visitor, a device through --bind) gets no name, so
it records nothing, is asked nothing, and what it sends is ignored
(Lamdera.CLI.Live.allowedFromClient).
-}

import Prelude hiding (init)
import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Exception (SomeException, finally, try)
import Control.Monad (guard, join)
import Control.Monad.Except (ExceptT(..), liftEither, runExceptT)
import Data.Bifunctor (bimap)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Data.CaseInsensitive (CI)
import qualified Data.Char as Char
import Data.Either (isRight)
import Data.FileEmbed (bsToExp)
import Data.Functor.Identity (Identity(..))
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Language.Haskell.TH (runIO)
import Language.Haskell.TH.Syntax (addDependentFile)
import qualified System.Directory as Dir
import qualified System.Timeout as Timeout

import Snap.Core

import Lamdera
import qualified Lamdera.CLI.LocalOnly as LocalOnly
import qualified Lamdera.Relative
import SocketServer (Client, ClientId)
import qualified SocketServer



-- THE PAGES


data State =
  State
    { _runs :: TVar (Map.Map ClientId Run) -- every page of this computer since live started
    , _questions :: TVar (Map.Map Int (Map.Map ClientId Aeson.Object)) -- being asked, and the answers so far
    , _next :: TVar Int
    }


{-| One page load, by the letter its event ids start with (a12). -}
data Run =
  Run
    { _name :: T.Text
    , _session :: T.Text
    , _key :: Maybe T.Text -- once the page told it: before that it can't be asked anything
    , _version :: Maybe Int -- the build it runs, see Lamdera.CLI.Live.jsVersionMarker
    }


init :: IO State
init =
  State <$> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO 1


{-| A page of this computer connected: what to add to its setup message (see live.js). -}
joined :: State -> ClientId -> T.Text -> IO T.Text
joined state clientId session =
  atomically $ do
    runs <- readTVar (_runs state)
    let name = nextRun (fmap _name (Map.elems runs))
    writeTVar (_runs state) (Map.insert clientId (Run name session Nothing Nothing) runs)
    pure $ ",\"n\":\"" <> name <> "\""


{-| a, b, ... z, aa, ab, ...: the one after the last of those there were. Never one that is
free again: a12 is the same event for as long as `lamdera live` runs, or gone. -}
nextRun :: [T.Text] -> T.Text
nextRun =
  after . Maybe.fromMaybe "" . Maybe.listToMaybe . reverse . byLength id
  where
    after name =
      case T.unsnoc name of
        Nothing -> "a"
        Just (start, 'z') -> after start <> "a"
        Just (start, letter) -> T.snoc start (succ letter)


byLength :: (a -> T.Text) -> [a] -> [a]
byLength name =
  List.sortOn (\a -> (T.length (name a), name a))


{-| Whether a message from a page is for the timeline, see received. -}
isAnswer :: T.Text -> Bool
isAnswer text =
  "{\"t\":\"tla\"," `T.isPrefixOf` text || "{\"t\":\"tlrun\"," `T.isPrefixOf` text


{-| An answer of a page, or its key and its name: the one it was given, or the one it
already had when it reconnects. -}
received :: State -> ClientId -> T.Text -> IO ()
received state clientId text =
  case Aeson.decodeStrict (TE.encodeUtf8 text) of
    Just message
      | Just question <- number "q" message, Just (Aeson.Object answer) <- KeyMap.lookup "a" message ->
          -- (one that comes too late has no question anymore, and is dropped)
          atomically $ modifyTVar' (_questions state) $ Map.adjust (Map.insert clientId answer) (round question)
      | Just name <- textField "n" message, isName name, Just key <- textField "k" message ->
          atomically $ modifyTVar' (_runs state) $
            Map.adjust (\run -> run { _name = name, _key = Just key, _version = round <$> number "v" message }) clientId
    _ ->
      pure ()
  where
    isName name = not (T.null name) && T.length name <= 3 && T.all (\c -> c >= 'a' && c <= 'z') name



-- THE SCRIPT IN THEM


{-| Serves the page of the app, for a page on this computer with the script that records and
answers: between the app's JS and live.js, which looks for it before it starts the app. Neither
a visitor's page has it, nor what `lamdera make` writes. -}
writePage :: BS.ByteString -> Snap ()
writePage page = do
  request <- getRequest
  case endOfJs page of
    Just (_, rest) | LocalOnly.isLocalRequest request ->
      mapM_ writeBS
        [ BS.take (BS.length page - BS.length rest) page
        , "\n(function() { var module = { exports: {} };\n", timelineJs
        , "\nwindow.__lamdera_timeline_page = module.exports.page; })();", rest
        ]
    _ ->
      writeBS page


{-| The end of the app's JS, which can be 10 MB, and what comes after it in the page. Nothing
for the page of compile errors. -}
endOfJs :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
endOfJs page =
  let
    marker = "\n// lamdera-elm-js-end" -- see Generate.Html
    (js, found) = BS.breakSubstring marker (BS.drop (BS.length page - 200000) page)
  in
  if BS.null found then Nothing else Just (js, BS.drop (BS.length marker) found)


-- addDependentFile: see Lamdera.Live.lamderaLive
timelineJs :: BS.ByteString
timelineJs =
  $(do  addDependentFile "extra/timeline.js"
        bsToExp =<< runIO (Lamdera.Relative.readByteString "extra/timeline.js"))



-- ASKING THEM


{-| What each of these pages answers, or why it did not. -}
ask :: Traversable pages => State -> TVar [Client] -> Aeson.Object -> pages Page -> IO (pages (Either T.Text Aeson.Object))
ask state mClients query pages = do
  question <- atomically $ do
    question <- readTVar (_next state)
    writeTVar (_next state) (question + 1)
    modifyTVar' (_questions state) (Map.insert question Map.empty)
    pure question

  let
    send (clientId, run) =
      SocketServer.sendImpl mClients clientId $ jsonText $ Aeson.object
        [ "t" Aeson..= ("tl" :: T.Text), "k" Aeson..= _key run, "q" Aeson..= question, "r" Aeson..= query ]
    -- Left, around the answer, as long as there is none
    answers = do
      heard <- Map.findWithDefault Map.empty question <$> readTVar (_questions state)
      connected <- fmap fst <$> readTVar mClients
      pure $ flip fmap pages $ \(clientId, run) ->
        case Map.lookup clientId heard of
          Just answer -> Right $ maybe (Right answer) Left (textField "error" answer)
          Nothing | clientId `notElem` connected -> Right $ Left $ "The page of run " <> _name run <> " was reloaded or closed just now: ask again."
          Nothing -> Left $ "The page of run " <> _name run <> " did not answer: is it busy, does it show a dialog, or did its tab go to another address?"

  (do
    mapM_ (\page -> try (send page) :: IO (Either SomeException ())) pages
    _ <- Timeout.timeout 10000000 $ atomically $ answers >>= check . all isRight
    fmap join <$> atomically answers
   ) `finally` atomically (modifyTVar' (_questions state) (Map.delete question))


type Page =
  (ClientId, Run)


localPages :: State -> TVar [Client] -> STM [Page]
localPages state mClients = do
  clients <- readTVar mClients
  runs <- readTVar (_runs state)
  pure $ byLength (_name . snd) [ (clientId, run) | (clientId, _) <- clients, Just run <- [Map.lookup clientId runs], Maybe.isJust (_key run) ]



-- THE ENDPOINT


{-| On every answer, for `lamdera timeline` to know it asked a `lamdera live` that has one,
and not whatever else listens at that port. -}
header :: CI BS.ByteString
header =
  "X-Lamdera-Timeline"


{-| POST /_x/timeline, with the command as a JSON object: {"cmd": "show", "id": "a12"}. It goes
to the pages as it is, see `answer` in extra/timeline.js. The answer is the text to print, with
the status 400 when it says what is wrong. `ifBuilt` gives the page as `lamdera live` serves
it, or Nothing during a build. -}
serve :: State -> FilePath -> Int -> IO (Maybe BS.ByteString) -> TVar [Client] -> TVar (Maybe ClientId) -> Snap ()
serve state root port ifBuilt mClients mLeader = do
  request <- getRequest
  guard (LocalOnly.pathSegments request == ["_x", "timeline"])
  body <- readRequestBody 100000
  reply <- liftIO $ maybe (pure (Left "The body must be a JSON object, like {\"cmd\": \"list\"}")) handle (Aeson.decode body)
  modifyResponse $ either (const (setResponseStatus 400 "Problem")) (const id) reply
  modifyResponse $ setContentType "text/plain; charset=utf-8"
  modifyResponse $ setHeader header "1"
  writeBS $ TE.encodeUtf8 $ either id id reply
  getResponse >>= finishWith
  where
    handle :: Aeson.Object -> IO (Either T.Text T.Text)
    handle query = do
      here <- T.pack <$> Dir.canonicalizePath root
      built <- ifBuilt
      pages <- atomically $ localPages state mClients
      let old = notCurrent built (fmap snd pages)
      case (textField "root" query, pages) of
        (Just other, _) | other /= here ->
          pure $ Left $ "The `lamdera live` at port " <> T.pack (show port) <> " is of another project: " <> here
        (_, []) ->
          pure $ Left $ maybe (noPage port) (\why -> "No page of the app is open: " <> why <> ".") old
        (_, firstPage : _) ->
          -- (on what went wrong too: a field that is not there may only be new)
          let note = maybe id (\why text -> "This is of the code from before the last edit: " <> why <> ".\n" <> text) old in
          bimap note note <$> command query firstPage pages

    command :: Aeson.Object -> Page -> [Page] -> IO (Either T.Text T.Text)
    command query_ firstPage pages = do
      leader <- readTVarIO mLeader
      runs <- readTVarIO (_runs state)
      let
        query = KeyMap.insert "names" (names runs) query_
        run = textField "run" query
        open = fmap (_name . snd) pages
        gone = byLength id $ List.nub [ _name r | r <- Map.elems runs, Maybe.isJust (_key r), _name r `notElem` open ]
        -- The page of the backend is the one meant when none is named: with one page open,
        -- which is nearly always, that is it. (It can also run in the page of a visitor.)
        backendPage = Maybe.fromMaybe firstPage (leader >>= \clientId -> List.find ((== clientId) . fst) pages)
        -- of a run, a, or an event of it, a12
        pageOf id_ = ExceptT $ pure $ maybe (Left (notOpen gone open id_)) Right $ List.find ((== runOf id_) . _name . snd) pages
        askOne page asked = ExceptT $ runIdentity <$> ask state mClients asked (Identity page)
      runExceptT $
        case textField "cmd" query of
          Just "list" -> do
            asked <- maybe (pure pages) (fmap pure . pageOf) run
            -- The pages it is not of know an event by its time
            since <- for (textField "since" query) $ \id_ -> do
              page <- pageOf id_
              KeyMap.lookup "at" <$> askOne page (KeyMap.fromList [ ("cmd", "at"), ("id", Aeson.String id_) ])
            answers <- liftIO $ ask state mClients (maybe id (KeyMap.insert "sinceAt") (join since) query) asked
            liftEither $ listOf query (length pages > 1) gone answers
          _ -> do
            page <- maybe (pure backendPage) pageOf (textField "id" query <|> run)
            Maybe.fromMaybe "" . textField "text" <$> askOne page query


{-| Why the pages do not run the code that is on disk, as far as is known here: an edit that the
watcher has not reported yet is not. -}
notCurrent :: Maybe BS.ByteString -> [Run] -> Maybe T.Text
notCurrent built runs =
  case built of
    Nothing -> Just "the app is being compiled"
    Just page ->
      case endOfJs page of
        Nothing -> Just "the app does not compile (`lamdera make src/Frontend.elm src/Backend.elm --output=/dev/null` shows why)"
        Just (js, _) | any ((< versionOf js) . _version) runs -> Just "the page has yet to load the new build"
        _ -> Nothing
  where
    -- See Lamdera.CLI.Live.jsVersionMarker. Nothing without a live session
    versionOf js =
      let marker = "this.__lamderaJsVersion = " in
      fst <$> BSC.readInt (BS.drop (BS.length marker) (snd (BS.breakSubstring marker js)))


noPage :: Int -> T.Text
noPage port =
  let url = "http://localhost:" <> T.pack (show port) in
  "No page of the app is open, so nothing runs: the backend runs in a page too. Open " <> url
    <> " in a browser, or without a screen:\n\n    " <> headlessChrome url
    <> "\n\nOne that is reloading after an edit is back in a moment. One that shows \"Initialization Error\" does not run: a value of the app threw as its code was loaded, like a Debug.todo in the init of the backend."


{-| The command that opens a page without a screen, on this system. -}
headlessChrome :: T.Text -> T.Text
headlessChrome url =
  case ostype of
    MacOS -> "\"/Applications/Google Chrome.app/Contents/MacOS/Google Chrome\" " <> flags <> " --user-data-dir=$(mktemp -d) " <> url <> " &"
    Windows -> "start chrome " <> flags <> " --user-data-dir=%TEMP%\\lamdera-chrome " <> url
    _ -> "google-chrome " <> flags <> " --user-data-dir=$(mktemp -d) " <> url <> " &"
  where
    flags = "--headless=new --mute-audio"


notOpen :: [T.Text] -> [T.Text] -> T.Text -> T.Text
notOpen gone open id_ =
  id_ <> (if runOf id_ `elem` gone then " went with its page, which was reloaded or closed." else " is not in any page that is open.")
    <> " Open now: " <> T.intercalate ", " open <> " (see `lamdera timeline`)."


-- a for a12
runOf :: T.Text -> T.Text
runOf =
  T.takeWhile Char.isAlpha


{-| Short names for the ids of clients and sessions, which are long and mean nothing. -}
names :: Map.Map ClientId Run -> Aeson.Value
names runs =
  let
    byName = byLength (_name . snd) (Map.toList runs)
    sessions = [ (_session run, "session " <> _name run) | (_, run) <- reverse byName ] -- the first page of a session names it
    clients = [ (clientId, "client " <> _name run) | (clientId, run) <- byName ]
  in
  Aeson.object [ (Key.fromText k, Aeson.String v) | (k, v) <- sessions ++ clients ]



-- LISTS


{-| The last rows of all pages, in the order they happened, under which runs there are when that
matters: with several, or when the list has all there is and that is not all there was. A list
without the rows of a page that failed is a problem too: what was asked for may be in those. -}
listOf :: Aeson.Object -> Bool -> [T.Text] -> [Either T.Text Aeson.Object] -> Either T.Text T.Text
listOf query isSeveral gone answers =
  let
    failures = [ e | Left e <- answers ]
    answered = [ o | Right o <- answers ]
    runs = [ run | o <- answered, Just (Aeson.Object run) <- [KeyMap.lookup "run" o] ]
    limit = maybe maxBound round (number "limit" query)
    sorted = List.sortOn (number "at") (concatMap (objects "rows") answered) -- stable
    rows = drop (length sorted - limit) sorted
    isSince = KeyMap.member "since" query
    isFromStart = not isSince && length rows < limit
    isCut = any ((/= Just 1) . number "oldest") runs || not (null gone)
  in
  if null answered
    then Left (T.intercalate "\n" failures)
    else (if null failures then Right else Left) $ T.intercalate "\n" $
      [ describeRuns runs (if isFromStart then gone else []) | isSeveral || null rows || (isFromStart && isCut) ]
        ++ (if null rows then [ if isSince then "Nothing since." else "No events." ] else Maybe.mapMaybe (textField "text") rows)
        ++ failures


-- open: c since 23:01:02 (runs the backend), d since 23:01:05 (d118 is the oldest event kept); gone with their pages: a, b
describeRuns :: [Aeson.Object] -> [T.Text] -> T.Text
describeRuns open gone =
  let
    text name run = Maybe.fromMaybe "?" (textField name run)
    about run =
      [ "runs the backend" | KeyMap.lookup "backend" run == Just (Aeson.Bool True) ]
        ++ [ text "run" run <> T.pack (show (round oldest :: Int)) <> " is the oldest event kept" | Just oldest <- [number "oldest" run], oldest > 1 ]
    parentheses notes = if null notes then "" else " (" <> T.intercalate ", " notes <> ")"
  in
  "open: " <> T.intercalate ", " [ text "run" run <> " since " <> T.take 8 (text "since" run) <> parentheses (about run) | run <- open ]
    <> (if null gone then "" else "; gone with their pages: " <> (if length gone > 3 then "…, " else "") <> T.intercalate ", " (drop (length gone - 3) gone))



-- JSON


textField :: T.Text -> Aeson.Object -> Maybe T.Text
textField name o =
  case KeyMap.lookup (Key.fromText name) o of
    Just (Aeson.String text) -> Just text
    _ -> Nothing


number :: T.Text -> Aeson.Object -> Maybe Double
number name o =
  case KeyMap.lookup (Key.fromText name) o of
    Just (Aeson.Number n) -> Just (realToFrac n)
    _ -> Nothing


objects :: T.Text -> Aeson.Object -> [Aeson.Object]
objects name o =
  case fmap Aeson.fromJSON (KeyMap.lookup (Key.fromText name) o) of
    Just (Aeson.Success list) -> list
    _ -> []


jsonText :: Aeson.Value -> T.Text
jsonText value =
  TE.decodeUtf8 (BSL.toStrict (Aeson.encode value))
