module RPC exposing (lamdera_handleEndpoints)

{-| An app's RPC module. Test.Check puts a config item in at the placeholder.
-}

import Env
import Types exposing (BackendModel)


lamdera_handleEndpoints : { endpoint : String } -> BackendModel -> ( String, BackendModel, Cmd msg )
lamdera_handleEndpoints args model =
    ( args.endpoint {- rpcConfigPlaceholder -}, model, Cmd.none )
