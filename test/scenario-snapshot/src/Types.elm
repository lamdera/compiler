module Types exposing (..)

{-| The project of Test.Snapshot: core types that reach every shape in WireTypes. -}

import Browser exposing (UrlRequest)
import Browser.Navigation exposing (Key)
import Url exposing (Url)
import WireTypes


type alias FrontendModel =
    { key : Key
    , message : String
    }


type alias BackendModel =
    { message : String
    , allTypes : WireTypes.AllTypes
    , another : WireTypes.AnotherParamRecord String
    , external : WireTypes.ExternalRecord Int
    }


type FrontendMsg
    = UrlClicked UrlRequest
    | UrlChanged Url
    | NoOpFrontendMsg


type ToBackend
    = NoOpToBackend


type BackendMsg
    = NoOpBackendMsg


type ToFrontend
    = NoOpToFrontend
