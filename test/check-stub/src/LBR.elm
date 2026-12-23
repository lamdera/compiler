module LBR exposing (main)

{-| Stand-in for the runtime's LBR, the module `lamdera check` builds backend-app.js from in
production. Only runs the project's Backend.app and RPC.lamdera_handleEndpoints, so their
code is in the output.
-}

import Backend
import LamderaGenerated
import RPC


main =
    Platform.worker
        { init =
            \() ->
                let
                    ( model, cmd ) =
                        Backend.app.init

                    ( _, afterRpc, _ ) =
                        RPC.lamdera_handleEndpoints { endpoint = String.fromInt LamderaGenerated.currentVersion } model
                in
                ( afterRpc, cmd )
        , update = Backend.app.update
        , subscriptions = Backend.app.subscriptions
        }
