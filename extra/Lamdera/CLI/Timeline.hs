{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Lamdera.CLI.Timeline where

{- `lamdera timeline`: what happened in the app of a running `lamdera live`, for someone who
is not looking at a browser, like a coding agent. Each msg with what it changed and which
Cmds it gave, and the models after any of them.

This only passes the question on to `lamdera live` and prints the answer: the pages of the
app know what happened (extra/timeline.js), and Lamdera.Timeline asks them.

Output is short by default, as an agent pays for reading it: values are cut, and --full
shows them whole. The exit code is 1 for any problem.
-}

import Control.Exception (try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Char as Char
import qualified Data.Maybe as Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types.Status as HttpStatus
import qualified System.Directory as Dir
import qualified System.Exit as Exit
import qualified System.IO as IO

import Terminal (Parser(..))

import Lamdera
import qualified Lamdera.Timeline as Timeline


data Args
  = List
  | Show String
  | Model (Maybe String) (Maybe String) -- after which event, and which part of it
  deriving (Show, Eq)


data Flags =
  Flags
    { _full :: Bool
    , _since :: Maybe String
    , _run :: Maybe String
    , _kind :: Maybe String
    , _msg :: Maybe String
    , _not :: Maybe String
    , _limit :: Maybe Int
    , _port :: Maybe Int
    }
    deriving (Show, Eq)



-- ARGUMENTS


{-| An event: the letter of its page load and a number, a12. -}
event_ :: Parser String
event_ =
  Parser
    { _singular = "event"
    , _plural = "events"
    , _parser = \s -> if isEvent s then Just s else Nothing
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["a12"]
    }


isEvent :: String -> Bool
isEvent s =
  let (letters, digits) = span Char.isAsciiLower s in
  not (null letters) && not (null digits) && all Char.isDigit digits


{-| A part of the models: fe or be, then fields, keys and indexes as the output writes them. -}
path_ :: Parser String
path_ =
  Parser
    { _singular = "path"
    , _plural = "paths"
    , _parser = \s -> if isPath s then Just s else Nothing
    , _suggest = \_ -> return []
    , _examples = \_ -> return ["fe.draft", "be.todos"]
    }


isPath :: String -> Bool
isPath s =
  take 2 s `elem` ["fe", "be"] && take 1 (drop 2 s) `elem` ["", ".", "["]


kinds :: [String]
kinds =
  [ "fe", "toFrontend", "be", "toBackend", "rpc", "set", "frontend", "backend" ]



-- RUN


run :: Args -> Flags -> IO ()
run args flags = do
  root <- getProjectRootMaybe >>= traverse Dir.canonicalizePath
  answer <- post (Maybe.fromMaybe 8000 (_port flags)) (toRequest args flags ++ [ ("root", Aeson.toJSON r) | Just r <- [root] ])
  -- UTF-8 whatever the locale is, which IO.putStrLn would not be
  case answer of
    Right text -> BSC.putStrLn text
    Left problem -> BSC.hPutStrLn IO.stderr problem >> Exit.exitFailure


{-| The fields of what to ask for, see Lamdera.Timeline.serve. -}
toRequest :: Args -> Flags -> [(T.Text, Aeson.Value)]
toRequest args flags =
  let
    text name value = [ (name, Aeson.String (T.pack v)) | Just v <- [value] ]
    fields =
      case args of
        List ->
          text "cmd" (Just "list") ++ text "since" (_since flags) ++ text "kind" (_kind flags) ++ text "msg" (_msg flags) ++ text "not" (_not flags)
            ++ [ ("limit", Aeson.toJSON (Maybe.fromMaybe 30 (_limit flags))) ] -- an agent pays for each line
        Show event -> text "cmd" (Just "show") ++ text "id" (Just event)
        Model event path -> text "cmd" (Just "model") ++ text "id" event ++ text "path" path
  in
  fields ++ text "run" (_run flags) ++ [ ("full", Aeson.Bool True) | _full flags ]


post :: Int -> [(T.Text, Aeson.Value)] -> IO (Either BSC.ByteString BSC.ByteString)
post port fields = do
  manager <- HTTP.newManager $ HTTP.managerSetProxy HTTP.noProxy HTTP.defaultManagerSettings
  request <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> "/_x/timeline")
  result <- try $ HTTP.httpLbs request
    { HTTP.method = "POST"
    , HTTP.requestBody = HTTP.RequestBodyLBS $ Aeson.encode $ Aeson.object [ (Key.fromText name, value) | (name, value) <- fields ]
    }
    manager
  let at = "port " <> T.pack (show port)
  pure $
    case result of
      Left (_ :: HTTP.HttpException) ->
        Left $ TE.encodeUtf8 $ "No `lamdera live` answers at " <> at <> ": is it at another --port? Else start it in the background, `lamdera live > /tmp/live.log 2>&1 &`, and open the app in a browser."
      Right response
        | Maybe.isNothing (lookup Timeline.header (HTTP.responseHeaders response)) ->
            Left $ TE.encodeUtf8 $ "What answers at " <> at <> " is not a `lamdera live` with a timeline: an older version, or something else. Is it the right --port?"
        | otherwise ->
            (if HttpStatus.statusCode (HTTP.responseStatus response) == 200 then Right else Left) (BSL.toStrict (HTTP.responseBody response))
