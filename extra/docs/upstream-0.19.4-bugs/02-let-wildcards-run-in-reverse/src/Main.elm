module Main exposing (main)


main : Program () () ()
main =
    let
        _ =
            Debug.log "a" "start"

        _ =
            Debug.log "b" "second"

        _ =
            Debug.log "c" "end"

        x =
            Debug.log "x" "named"
    in
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , update = \_ m -> ( m, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
