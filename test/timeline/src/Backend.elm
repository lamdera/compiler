module Backend exposing (app)

import Dict
import Lamdera exposing (ClientId, SessionId)
import SeqDict
import Set
import Task
import Time
import Types exposing (..)


app =
    Lamdera.backend
        { init = init
        , update = update
        , updateFromFrontend = updateFromFrontend
        , subscriptions =
            \_ ->
                Sub.batch
                    [ Lamdera.onConnect ClientConnected
                    , Lamdera.onDisconnect ClientDisconnected
                    ]
        }


init : ( BackendModel, Cmd BackendMsg )
init =
    ( { todos = SeqDict.empty
      , nextId = 1
      , clients = Dict.empty
      , log = []
      , tags = Set.empty
      }
    , Cmd.none
    )


update : BackendMsg -> BackendModel -> ( BackendModel, Cmd BackendMsg )
update msg model =
    case msg of
        ClientConnected sessionId clientId ->
            let
                clients =
                    Dict.insert clientId sessionId model.clients
            in
            ( { model | clients = clients }
            , Cmd.batch
                [ Lamdera.sendToFrontend clientId (AllTodos (SeqDict.toList model.todos))
                , Lamdera.broadcast (ClientCount (Dict.size clients))
                ]
            )

        ClientDisconnected _ clientId ->
            ( { model | clients = Dict.remove clientId model.clients }, Cmd.none )

        Added _ title time ->
            let
                todos =
                    SeqDict.insert (Id model.nextId) { title = title, done = False } model.todos
            in
            ( { model
                | todos = todos
                , nextId = model.nextId + 1
                , log = (title ++ " " ++ String.fromInt (Time.posixToMillis time)) :: model.log
                , tags = Set.insert (String.left 1 title) model.tags
              }
            , Lamdera.broadcast (AllTodos (SeqDict.toList todos))
            )


updateFromFrontend : SessionId -> ClientId -> ToBackend -> BackendModel -> ( BackendModel, Cmd BackendMsg )
updateFromFrontend _ clientId msg model =
    case msg of
        AddTodo title ->
            ( model, Task.perform (Added clientId title) Time.now )

        ToggleTodo id ->
            let
                todos =
                    SeqDict.updateIfExists id (\todo -> { todo | done = not todo.done }) model.todos
            in
            ( { model | todos = todos }
            , Lamdera.broadcast (AllTodos (SeqDict.toList todos))
            )
