module Main exposing (main)

{-| A table from the web. Each visitor uses a key of their own; the page keeps it nowhere.
-}

import Automatio
import Automatio.Columns as Columns
import Browser
import Html exposing (Html)
import Html.Attributes as Attributes
import Html.Events as Events
import Process
import Task



-- WHAT TO ASK


type alias Bridge =
    { name : String
    , city : String
    , span : Float
    , year : Maybe Int
    }


bridges : String -> Automatio.Question (Automatio.Table Bridge)
bridges place =
    Automatio.table ("The five longest suspension bridges in " ++ place ++ ", longest first")
        (Columns.row Bridge
            |> Columns.text "name" ""
            |> Columns.text "city" "the nearest city"
            |> Columns.float "span" "main span in metres"
            |> Columns.maybeInt "year" "year of opening"
        )



-- MODEL


type alias Model =
    { key : String
    , place : String
    , state : State
    }


type State
    = Ready
    | Waiting Float
    | Here (Automatio.Answer (Automatio.Table Bridge))
    | Broken String


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( { key = "", place = "Europe", state = Ready }, Cmd.none )
        , update = update
        , subscriptions = \_ -> Sub.none
        , view = view
        }



-- UPDATE


type Msg
    = KeyTyped String
    | PlaceTyped String
    | Asked
    | Started (Result Automatio.Error (Automatio.Job (Automatio.Table Bridge)))
    | Looked (Automatio.Job (Automatio.Table Bridge)) (Result Automatio.Error (Automatio.Progress (Automatio.Table Bridge)))


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        KeyTyped key ->
            ( { model | key = key }, Cmd.none )

        PlaceTyped place ->
            ( { model | place = place }, Cmd.none )

        Asked ->
            ( { model | state = Waiting 0 }
            , Automatio.start (Automatio.client model.key) (bridges model.place)
                |> Task.attempt Started
            )

        Started (Ok job) ->
            ( model, look model job )

        Looked job (Ok (Automatio.Working credits)) ->
            ( { model | state = Waiting credits }, look model job )

        Looked _ (Ok (Automatio.Done answer)) ->
            ( { model | state = Here answer }, Cmd.none )

        Started (Err problem) ->
            ( { model | state = Broken (Automatio.errorToString problem) }, Cmd.none )

        Looked _ (Err problem) ->
            ( { model | state = Broken (Automatio.errorToString problem) }, Cmd.none )


look : Model -> Automatio.Job (Automatio.Table Bridge) -> Cmd Msg
look model job =
    Process.sleep 4000
        |> Task.andThen (\_ -> Automatio.check (Automatio.client model.key) job)
        |> Task.attempt (Looked job)



-- VIEW


view : Model -> Html Msg
view model =
    Html.main_ []
        [ Html.h1 [] [ Html.text "The longest suspension bridges" ]
        , Html.p []
            [ Html.text "An example of the Elm package "
            , Html.a [ Attributes.href "https://package.elm-lang.org/packages/automatio-co/elm-automatio/latest/" ] [ Html.text "elm-automatio" ]
            , Html.text ". A language model at "
            , Html.a [ Attributes.href "https://automatio.ai" ] [ Html.text "Automatio" ]
            , Html.text " looks the answer up on the web. It can be wrong."
            ]
        , Html.form [ Events.onSubmit Asked ]
            [ Html.label []
                [ Html.text "In "
                , Html.input [ Attributes.value model.place, Attributes.required True, Events.onInput PlaceTyped ] []
                ]
            , Html.label []
                [ Html.text "Your API key "
                , Html.input
                    [ Attributes.type_ "text"
                    , Attributes.class "key"
                    , Attributes.attribute "autocomplete" "off"
                    , Attributes.spellcheck False
                    , Attributes.required True
                    , Attributes.value model.key
                    , Events.onInput KeyTyped
                    ]
                    []
                ]
            , Html.button [ Attributes.disabled (isWaiting model.state) ] [ Html.text "Ask" ]
            ]
        , viewState model.state
        ]


isWaiting : State -> Bool
isWaiting state =
    case state of
        Waiting _ ->
            True

        _ ->
            False


viewState : State -> Html msg
viewState state =
    case state of
        Ready ->
            Html.p []
                [ Html.text "Make a key at "
                , Html.a [ Attributes.href "https://automatio.ai/integrations?tab=api-keys" ] [ Html.text "automatio.ai" ]
                , Html.text " with \"Agent runs\" switched on. It goes to automatio.ai only and is forgotten when you close this page."
                ]

        Waiting credits ->
            Html.p [] [ Html.text ("Looking on the web, this can take some minutes. " ++ String.fromFloat credits ++ " credits so far.") ]

        Broken why ->
            Html.p [ Attributes.class "broken" ] [ Html.text why ]

        Here answer ->
            Html.div []
                [ Html.table []
                    (Html.tr [] (List.map (\name -> Html.th [] [ Html.text name ]) [ "Bridge", "City", "Main span", "Opened" ])
                        :: List.map viewBridge answer.value.rows
                    )
                , if List.isEmpty answer.value.incomplete then
                    Html.text ""

                  else
                    Html.p [] [ Html.text (String.fromInt (List.length answer.value.incomplete) ++ " more came back with gaps.") ]
                , Html.p [] [ Html.text ("Sources, named by the language model. " ++ String.fromFloat answer.credits ++ " credits.") ]
                , Html.ul [] (List.map (\address -> Html.li [] [ Html.a [ Attributes.href address, Attributes.rel "nofollow noopener" ] [ Html.text address ] ]) answer.sources)
                ]


viewBridge : Bridge -> Html msg
viewBridge bridge =
    Html.tr []
        [ Html.td [] [ Html.text bridge.name ]
        , Html.td [] [ Html.text bridge.city ]
        , Html.td [] [ Html.text (String.fromFloat bridge.span ++ " m") ]
        , Html.td [] [ Html.text (Maybe.withDefault "unknown" (Maybe.map String.fromInt bridge.year)) ]
        ]
