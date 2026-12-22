port module Element exposing (main)

{-| As Main, for the root node of a Browser.element: it is mapped, and changes to another
tag, with an attribute the browser refuses on the root itself or on something in it.
-}

import Browser
import Html exposing (Html)
import Html.Attributes as A
import Html.Events as E


port showElement : (String -> msg) -> Sub msg


main : Program () ( String, Int ) ( String, Int )
main =
    Browser.element
        { init = \_ -> ( ( "good", 0 ), Cmd.none )
        , update = \( mode, by ) ( oldMode, n ) -> ( ( if mode == "" then oldMode else mode, n + by ), Cmd.none )
        , subscriptions = \_ -> showElement (\mode -> ( mode, 1 ))
        , view = \( mode, n ) -> Html.map (Tuple.pair "") (view mode n)
        }


view : String -> Int -> Html Int
view mode n =
    let
        bad where_ =
            if mode == where_ then
                [ A.attribute "not a name" "" ]

            else
                []
    in
    (if mode == "redraw" then
        Html.section

     else
        Html.div
    )
        (A.id "element" :: A.class ("c" ++ String.fromInt n) :: A.title mode :: bad "root")
        [ Html.button [ A.id "add-element", E.onClick 10 ] [ Html.text (String.fromInt n) ]
        , Html.p (bad "kid" ++ bad "redraw") []
        ]
