port module Main exposing (main)

{-| Every String function that goes Char by Char, for ../harness.js: strings with lone
surrogates (half of a surrogate pair) come in through a port, the Chars seen go out.
-}

import Platform
import Regex


port input : (String -> msg) -> Sub msg


port output : { name : String, codes : List (List Int), strings : List String, bools : List Bool } -> Cmd msg


codes : List Char -> List Int
codes =
    List.map Char.toCode


{-| How such strings come about: a Regex matches UTF-16 code unit by code unit, so its
callback gets each half of an emoji on its own.
-}
stripMarks : String -> String
stripMarks string =
    let
        nonAscii =
            Regex.fromString "[^\\u0000-\\u007f]" |> Maybe.withDefault Regex.never

        isMark c =
            Char.toCode c >= 768 && Char.toCode c <= 879
    in
    Regex.replace nonAscii
        (\{ match } ->
            if String.any isMark match || not (String.all (isMark >> not) match) then
                ""

            else
                match
        )
        (String.toLower string)


run : String -> Cmd msg
run s =
    output
        { name = s
        , codes =
            [ codes (String.toList s)
            , codes (String.foldr (::) [] s)
            , codes (List.reverse (String.foldl (::) [] s))
            , codes (unconsAll s)
            ]
        , strings =
            [ String.map identity s
            , String.filter (\_ -> True) s
            , String.fromList (String.toList s)
            , String.reverse s
            , stripMarks s
            ]
        , bools =
            [ String.any (\_ -> False) s
            , not (String.all (\_ -> True) s)
            , String.any (\c -> Char.toCode c >= 768 && Char.toCode c <= 879) s
            , not (String.all (\c -> Char.toCode c < 768 || Char.toCode c > 879) s)
            ]
        }


unconsAll : String -> List Char
unconsAll s =
    case String.uncons s of
        Just ( c, rest ) ->
            c :: unconsAll rest

        Nothing ->
            []


main : Program () () String
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , update = \s _ -> ( (), run s )
        , subscriptions = \_ -> input identity
        }
