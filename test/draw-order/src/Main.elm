port module Main exposing (main)

{-| The document title says what is drawn: "n" and the model. -}

import Browser
import Browser.Dom as Dom
import Task


port out : String -> Cmd msg


port set : (Int -> msg) -> Sub msg


type Msg
    = Set Int
    | Focused (Result Dom.Error ())
    | Ignored


main : Program () Int Msg
main =
    Browser.application
        { init = \_ _ _ -> ( 0, out "n0" )
        , view = \n -> { title = title n, body = [] }
        , update = update
        , subscriptions = \_ -> set Set
        , onUrlChange = \_ -> Ignored
        , onUrlRequest = \_ -> Ignored
        }


update : Msg -> Int -> ( Int, Cmd Msg )
update msg model =
    case msg of
        Set n ->
            ( n
            , Cmd.batch
                [ out (title n)
                , Task.attempt Focused (Dom.focus (title n))
                ]
            )

        Focused (Ok ()) ->
            if model == 10 then
                -- We are in an animation frame here (Dom.focus waits for one), so this
                -- is drawn straight away, before update returns to whatever called it
                ( 20, out (title 20) )

            else
                ( model, out "focused" )

        Focused (Err (Dom.NotFound id)) ->
            ( model, out ("not found: " ++ id) )

        Ignored ->
            ( model, Cmd.none )


title : Int -> String
title n =
    "n" ++ String.fromInt n
