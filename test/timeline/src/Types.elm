module Types exposing (..)

import Browser exposing (UrlRequest)
import Browser.Navigation exposing (Key)
import Dict exposing (Dict)
import Http
import Lamdera exposing (ClientId, SessionId)
import SeqDict exposing (SeqDict)
import Set exposing (Set)
import Time
import Url exposing (Url)


type Id
    = Id Int


type alias Todo =
    { title : String
    , done : Bool
    }


type alias FrontendModel =
    { key : Key
    , draft : String
    , todos : List ( Id, Todo )
    , clients : Int
    }


type alias BackendModel =
    { todos : SeqDict Id Todo
    , nextId : Int
    , clients : Dict ClientId SessionId
    , log : List String
    , tags : Set String
    }


type FrontendMsg
    = UrlClicked UrlRequest
    | UrlChanged Url
    | Typed String
    | Submitted
    | Toggled Id
    | GotText (Result Http.Error String)
    | Crashed


type ToBackend
    = AddTodo String
    | ToggleTodo Id


type BackendMsg
    = ClientConnected SessionId ClientId
    | ClientDisconnected SessionId ClientId
    | Added ClientId String Time.Posix


type ToFrontend
    = AllTodos (List ( Id, Todo ))
    | ClientCount Int
