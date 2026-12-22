port module LBR exposing (main)

{-| A backend that throws in every place a user's code runs, for the crash guards in the
backend injection (extra/Lamdera/Injection.hs). Named LBR so the compiler treats it as a
Lamdera backend. Run by ../harness.js.

`crash` throws for real: it reads a property of the flags whose getter throws (the first
time, it is 0 after that), so the error is a JS exception out of user code, in dev and --optimize builds alike.

-}

import Json.Decode as D
import LamderaGenerated
import LamderaHelpers
import Process
import Task
import Time


port trigger : (String -> msg) -> Sub msg


port out : String -> Cmd msg


type Msg
    = Trigger String
    | Tick Time.Posix
    | Later String
    | Done Int


type alias Model =
    { flags : D.Value
    , ticks : Int
    , applied : Int
    , subsCrash : Bool
    }


crash : Model -> Int
crash model =
    D.decodeValue (D.field "crash" D.int) model.flags
        |> Result.withDefault 0


serialize : Msg -> ( Int, Maybe String )
serialize msg =
    case msg of
        Trigger tag ->
            ( 1, Just tag )

        _ ->
            ( 2, Nothing )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Trigger "direct" ->
            -- outside of the scheduler: straight from the port's send
            ( { model | applied = model.applied + crash model }, Cmd.none )

        Trigger "later" ->
            -- inside of it: the msg of a Cmd
            ( model, Process.sleep 1 |> Task.perform (\_ -> Later "update") )

        Trigger "sync" ->
            -- the same, while this msg's own effects are being dispatched
            ( model, Task.succeed () |> Task.perform (\_ -> Later "update") )

        Trigger "tick" ->
            -- the next tick's update throws, inside elm/time's own process
            ( { model | ticks = -1 }, Cmd.none )

        Trigger "task" ->
            -- not in an update at all: a Task callback
            ( model
            , Process.sleep 1
                |> Task.map (\_ -> crash model)
                |> Task.perform Done
            )

        Trigger "port" ->
            -- the JS subscriber of `out` throws on this one
            ( model, out "throw" )

        Trigger "subscriptions" ->
            ( { model | subsCrash = True }, Cmd.none )

        Trigger _ ->
            ( { model | applied = model.applied + 1, subsCrash = False }
            , out ("applied:" ++ String.fromInt (model.applied + 1))
            )

        Later _ ->
            ( { model | applied = model.applied + 100 + crash model }, Cmd.none )

        Tick _ ->
            if model.ticks < 0 then
                ( { model | ticks = crash model }, Cmd.none )

            else
                ( { model | ticks = model.ticks + 1 }, out "tick" )

        Done _ ->
            ( model, out "done" )


main : Program D.Value Model Msg
main =
    let
        ensureOutputInclusion =
            -- Functions that aren't referenced get DCE'd, but the injection uses these from JS
            ( ( serialize, LamderaHelpers.decodeWireAnalytics, LamderaHelpers.decodeWirePayloadHeader )
            , ( Maybe.withDefault, LamderaGenerated.currentVersion )
            )
    in
    Platform.worker
        { init = \flags -> ( { flags = flags, ticks = 0, applied = 0, subsCrash = False }, Cmd.none )
        , update = update
        , subscriptions =
            \model ->
                Sub.batch
                    [ trigger Trigger
                    , if model.subsCrash then
                        Time.every (10 + toFloat (crash model)) Tick

                      else
                        Time.every 10 Tick
                    ]
        }
