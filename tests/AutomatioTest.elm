module AutomatioTest exposing (suite)

import Automatio
import Automatio.Columns as Columns exposing (Columns)
import Expect
import Json.Decode as Decode
import Test exposing (Test, describe, test)


type Kind
    = Rock
    | Gas


type alias Planet =
    { name : String
    , moons : Int
    , period : Maybe Float
    , kind : Kind
    , ring : Maybe Bool
    }


kinds : List ( String, Kind )
kinds =
    [ ( "rock", Rock ), ( "gas", Gas ) ]


planet : Columns Planet
planet =
    Columns.row Planet
        |> Columns.text "name" ""
        |> Columns.int "moons" "confirmed \"moons\""
        |> Columns.maybeFloat "period" "in days"
        |> Columns.oneOf kinds "kind" ""
        |> Columns.maybeBool "ring" ""


read : String -> Result String (Automatio.Answer (Automatio.Table Planet))
read rows =
    Automatio.decode (Automatio.table "Planets" planet) ("{\"rows\": [" ++ rows ++ "], \"sources\": [\"https://example.org/a\"]}")
        |> Result.mapError Decode.errorToString


suite : Test
suite =
    describe "Automatio"
        [ test "says what the columns are" <|
            \_ ->
                Columns.describe planet
                    |> Expect.equal
                        (String.join "\n"
                            [ "- \"name\": text"
                            , "- \"moons\": whole number (confirmed \"moons\")"
                            , "- \"period\": number (in days), or null"
                            , "- \"kind\": one of \"rock\", \"gas\""
                            , "- \"ring\": true or false, or null"
                            ]
                        )
        , test "reads rows" <|
            \_ ->
                read """{"name": "Earth", "moons": 1, "period": 365.256, "kind": "rock", "ring": false}"""
                    |> Result.map (.value >> .rows)
                    |> Expect.equal (Ok [ Planet "Earth" 1 (Just 365.256) Rock (Just False) ])
        , test "accepts null and a missing column where a gap is allowed" <|
            \_ ->
                read """{"name": "Saturn", "moons": 274, "period": null, "kind": "gas"}"""
                    |> Result.map (.value >> .rows)
                    |> Expect.equal (Ok [ Planet "Saturn" 274 Nothing Gas Nothing ])
        , test "keeps rows with gaps or values of another kind apart, in their order" <|
            \_ ->
                read """{"name": "A", "moons": null, "kind": "gas"}, {"name": "B", "moons": 1, "kind": "gas"}, {"name": "C", "moons": 1, "kind": "ice"}, {"name": "D", "moons": 1, "kind": "gas", "period": "long"}, 7, {"name": "E", "moons": 2, "kind": "rock"}"""
                    |> Result.map (\answer -> ( List.map .name answer.value.rows, List.length answer.value.incomplete ))
                    |> Expect.equal (Ok ( [ "B", "E" ], 4 ))
        , test "finds the object between words and in a code fence" <|
            \_ ->
                Automatio.decode (Automatio.words "?") "Here:\n```json\n{\"answer\": \" a {b} c \", \"sources\": [\"https://example.org\", \"none\", 3, \"javascript:alert(1)\"]}\n```"
                    |> Result.toMaybe
                    |> Expect.equal (Just { value = "a {b} c", sources = [ "https://example.org" ], credits = 0 })
        , test "an answer without sources is an answer" <|
            \_ ->
                Automatio.decode (Automatio.words "?") "{\"answer\": \"yes\"}"
                    |> Result.map .sources
                    |> Expect.equal (Ok [])
        , test "refuses other forms" <|
            \_ ->
                [ "I do not know.", "{\"answer\": \"\"}", "{\"answer\": null}", "}{", "", "{\"rows\": []}" ]
                    |> List.filterMap (Automatio.decode (Automatio.words "?") >> Result.toMaybe)
                    |> Expect.equal []
        , test "a job comes back from its id" <|
            \_ ->
                Automatio.jobFromId (Automatio.words "?") "abc"
                    |> Automatio.jobId
                    |> Expect.equal "abc"
        , test "errors are sentences" <|
            \_ ->
                [ Automatio.Unreachable, Automatio.Refused 401 "No", Automatio.NoAnswer "failed", Automatio.NoAnswer "awaiting_input", Automatio.OtherForm "x", Automatio.TakesLong "abc" ]
                    |> List.map Automatio.errorToString
                    |> List.all (String.endsWith ".")
                    |> Expect.equal True
        ]
