module Frontend exposing (app)

import Browser
import Browser.Navigation as Nav
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Lamdera
import Types exposing (..)
import Url


app =
    Lamdera.frontend
        { init = \_ key -> ( { key = key, draft = "", todos = [], clients = 0 }, Cmd.none )
        , onUrlRequest = UrlClicked
        , onUrlChange = UrlChanged
        , update = update
        , updateFromBackend = updateFromBackend
        , subscriptions = \_ -> Sub.none
        , view = view
        }


update : FrontendMsg -> FrontendModel -> ( FrontendModel, Cmd FrontendMsg )
update msg model =
    case msg of
        UrlClicked (Browser.Internal url) ->
            ( model, Nav.pushUrl model.key (Url.toString url) )

        UrlClicked (Browser.External url) ->
            ( model, Nav.load url )

        UrlChanged _ ->
            ( model, Cmd.none )

        Typed draft ->
            ( { model | draft = draft }, Cmd.none )

        Submitted ->
            ( { model | draft = "" }, Lamdera.sendToBackend (AddTodo model.draft) )

        Toggled id ->
            ( model, Lamdera.sendToBackend (ToggleTodo id) )

        GotText _ ->
            ( model, Cmd.none )

        Crashed ->
            ( { model | clients = modBy 0 model.clients }, Cmd.none )


updateFromBackend : ToFrontend -> FrontendModel -> ( FrontendModel, Cmd FrontendMsg )
updateFromBackend msg model =
    case msg of
        AllTodos todos ->
            ( { model | todos = todos }, Cmd.none )

        ClientCount n ->
            ( { model | clients = n }, Cmd.none )


view : FrontendModel -> Browser.Document FrontendMsg
view model =
    { title = "Todos"
    , body =
        [ input [ id "draft", value model.draft, onInput Typed ] []
        , button [ id "add", onClick Submitted ] [ text "Add" ]
        , a [ href "/other" ] [ text "other" ]
        , ul []
            (List.map
                (\( id_, todo ) ->
                    li [ onClick (Toggled id_), class "todo" ]
                        [ text
                            (todo.title
                                ++ (if todo.done then
                                        " (done)"

                                    else
                                        ""
                                   )
                            )
                        ]
                )
                model.todos
            )
        ]
    }
