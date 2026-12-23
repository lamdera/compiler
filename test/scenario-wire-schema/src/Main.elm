module Main exposing (main)

{-| Only here to be compiled: the wire schema is of the types in Types.elm. -}

import Platform
import Types


main : Program () Types.FrontendModel Types.FrontendMsg
main =
    Platform.worker
        { init = \_ -> ( { count = 0 }, Cmd.none )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
