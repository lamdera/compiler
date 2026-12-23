module LFR exposing (main)

{-| Stand-in for the runtime's LFR, the module `lamdera check` builds frontend-app.js from in
production.
-}

import Browser
import Frontend


main =
    Browser.application
        { init = \() url key -> Frontend.app.init url key
        , view = Frontend.app.view
        , update = Frontend.app.update
        , subscriptions = Frontend.app.subscriptions
        , onUrlRequest = Frontend.app.onUrlRequest
        , onUrlChange = Frontend.app.onUrlChange
        }
