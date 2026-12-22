port module Main exposing (main)

{-| A `view` that throws, in every way it can: `show` picks which. See ../harness.js.
-}

import Browser
import Browser.Events
import Html exposing (Html)
import Html.Attributes as A
import Html.Events as E
import Html.Keyed
import Html.Lazy


port show : (String -> msg) -> Sub msg


port frames : Int -> Cmd msg


type alias Model =
    { mode : String, n : Int, frames : Int }


type Msg
    = Show String
    | Clicked Int
    | Frame
    | Ignored


main : Program String Model Msg
main =
    Browser.application
        { init = \mode _ _ -> ( { mode = mode, n = 0, frames = 0 }, Cmd.none )
        , onUrlRequest = \_ -> Ignored
        , onUrlChange = \_ -> Ignored
        , update = update
        , subscriptions =
            \model ->
                Sub.batch
                    [ show Show
                    , if model.mode == "frames" then
                        Browser.Events.onAnimationFrame (\_ -> Frame)

                      else
                        Sub.none
                    ]
        , view = \model -> { title = "n" ++ String.fromInt (crashIf "title" model), body = body model }
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Show mode ->
            ( { model | mode = mode, n = model.n + 1 }, Cmd.none )

        Clicked by ->
            ( { model | n = model.n + by }, Cmd.none )

        Frame ->
            ( { model | frames = model.frames + 1 }, frames model.frames )

        Ignored ->
            ( model, Cmd.none )


{-| The kernel's own modBy 0 crash, in dev and --optimize builds alike.
-}
crashIf : String -> Model -> Int
crashIf mode model =
    if mode == model.mode then
        modBy (model.n - model.n) 1

    else
        model.n


body : Model -> List (Html Msg)
body model =
    [ -- changes before the place that throws, which must not be seen
      Html.p [ A.id "n", A.class ("c" ++ String.fromInt model.n), A.title model.mode ]
        [ Html.text (String.fromInt model.n) ]
    , Html.input [ A.id "input" ] []
    , Html.Lazy.lazy2 lazily "lazy" model
    , Html.map Clicked (Html.div [] [ Html.Lazy.lazy (nested "nested") model ])
    , Html.Keyed.ul [ A.id "keyed" ]
        (List.map (\key -> ( String.fromInt key, Html.Lazy.lazy2 item key model ))
            -- moves, removes and adds
            (if modBy 2 model.n == 0 then
                [ 1, 2, 3, 4 ]

             else
                [ 4, 2, 5, 1 ]
            )
        )
    , if model.mode == "new" then
        Html.div [] [ Html.Lazy.lazy2 lazily "new" model ]

      else
        Html.text ""
    , case model.mode of
        "attribute" ->
            -- the browser refuses this one, in the middle of the patching
            Html.p [ A.attribute "not a name" "" ] []

        "tag" ->
            Html.node "not a tag" [] []

        _ ->
            Html.p [] [ Html.text "end" ]
    ]


lazily : String -> Model -> Html Msg
lazily mode model =
    Html.p [] [ Html.text (mode ++ String.fromInt (crashIf mode model)) ]


{-| A lazy in a lazy, under a map.
-}
nested : String -> Model -> Html Int
nested mode model =
    Html.section [] [ Html.Lazy.lazy2 inner mode model ]


inner : String -> Model -> Html Int
inner mode model =
    Html.button [ A.id "add", E.onClick 10 ] [ Html.text ("add" ++ String.fromInt (crashIf mode model)) ]


item : Int -> Model -> Html Msg
item key model =
    Html.li []
        [ Html.text
            (String.fromInt key
                ++ ":"
                ++ String.fromInt
                    (if key == 2 then
                        crashIf "keyed" model

                     else if key == 4 then
                        crashIf "frames" model

                     else
                        model.n
                    )
            )
        ]
