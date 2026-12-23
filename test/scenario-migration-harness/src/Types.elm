module Types exposing (..)

{-| Version 2 of the app of Test.Lamdera.Evergreen.TestMigrationHarness: every way a
migration can go, against Evergreen/V1/Types.elm.
-}


type alias FrontendModel =
    { message : String
    }


type alias BackendModel =
    { message : String
    , count : Int
    }


type FrontendMsg
    = NoOpFrontendMsg


type ToBackend
    = NoOpToBackend
    | Count Int


type BackendMsg
    = NoOpBackendMsg


type ToFrontend
    = Counted Int
