port module Main exposing (main)

import Automatio
import Automatio.Columns as Columns
import Json.Encode as Encode
import Task


port out : Encode.Value -> Cmd msg


type alias Planet =
    { name : String, moons : Int, distance : Float, years : Float }


planets : Automatio.Question (Automatio.Table Planet)
planets =
    Automatio.table "All eight planets of the solar system"
        (Columns.row Planet
            |> Columns.text "name" ""
            |> Columns.int "moons" "confirmed moons"
            |> Columns.float "distance" "mean distance from the sun in astronomical units"
            |> Columns.float "years" "orbital period in years"
        )


type Msg
    = Got (Result Automatio.Error (Automatio.Answer (Automatio.Table Planet)))


main : Program { server : Maybe String, key : Maybe String } () Msg
main =
    Platform.worker
        { init =
            \flags ->
                ( ()
                , Automatio.ask
                    (case flags.key of
                        Just key ->
                            Automatio.client key

                        Nothing ->
                            Automatio.withServer (Maybe.withDefault "" flags.server)
                    )
                    planets
                    |> Task.attempt Got
                )
        , update = \(Got result) model -> ( model, out (show result) )
        , subscriptions = \_ -> Sub.none
        }


show : Result Automatio.Error (Automatio.Answer (Automatio.Table Planet)) -> Encode.Value
show result =
    case result of
        Ok answer ->
            Encode.object
                [ ( "rows", Encode.list (\row -> Encode.list identity [ Encode.string row.name, Encode.int row.moons, Encode.float row.distance, Encode.float row.years ]) answer.value.rows )
                , ( "incomplete", Encode.int (List.length answer.value.incomplete) )
                , ( "sources", Encode.list Encode.string answer.sources )
                , ( "credits", Encode.float answer.credits )
                ]

        Err problem ->
            Encode.object [ ( "error", Encode.string (Automatio.errorToString problem) ) ]
