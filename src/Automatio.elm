module Automatio exposing
    ( Client, client, withServer
    , Question, words, table, Table, decode
    , ask, Answer
    , start, check, Job, jobId, jobFromId, Progress(..)
    , Error(..), errorToString
    )

{-| Ask a question in plain words. A language model at [Automatio](https://automatio.ai) looks for the answer on the web
and you get text, or rows of your own type, together with the addresses of the pages behind them.

    import Automatio
    import Automatio.Columns as Columns

    type alias Planet =
        { name : String, moons : Int }

    planets : Automatio.Question (Automatio.Table Planet)
    planets =
        Automatio.table "All eight planets of the solar system"
            (Columns.row Planet
                |> Columns.text "name" ""
                |> Columns.int "moons" "confirmed moons"
            )

    getPlanets : String -> Cmd Msg
    getPlanets key =
        Automatio.ask (Automatio.client key) planets
            |> Task.attempt GotPlanets


# Client

@docs Client, client, withServer


# Questions

@docs Question, words, table, Table, decode


# Ask and wait

@docs ask, Answer


# Ask now, look later

An answer takes from ten seconds to some minutes. With a `Job` you can show progress, or keep its id and come back after
the page was closed.

@docs start, check, Job, jobId, jobFromId, Progress


# What can go wrong

@docs Error, errorToString

-}

import Automatio.Columns as Columns exposing (Columns)
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Process
import Task exposing (Task)
import Time
import Url



-- CLIENT


{-| Where questions go, and with which API key.
-}
type Client
    = Client { server : String, key : Maybe String }


{-| A client with an API key from [automatio.ai](https://automatio.ai/integrations?tab=api-keys), with "Agent runs"
switched on.

**Everything in a web page can be read by its visitors.** So never compile your own key into a page that others open.
Let each person type in a key of their own, or use [`withServer`](#withServer).

-}
client : String -> Client
client key =
    Client { server = "https://automatio.ai/api/v1", key = Just (String.trim key) }


{-| A client without a key that talks to your own server. Your server adds the key and passes the request on to
`https://automatio.ai/api/v1`, for the two addresses this package uses:

    POST / agent

    GET
        / agent
        /< id
        > Automatio.withServer "/api/automatio"

Decide there who may ask and how often: each question uses credits of your account.

-}
withServer : String -> Client
withServer address =
    Client { server = address, key = Nothing }



-- QUESTIONS


{-| A question whose answer is an `a`.
-}
type Question a
    = Question String (Decoder a)


{-| A question that is answered in words.

    Automatio.words "When was Elm 0.19 released?"

-}
words : String -> Question String
words question =
    Question
        (question
            ++ "\n\nAnswer with one JSON object and nothing else: {\"answer\": \"...\", \"sources\": [...]}. The answer is plain text in the language of the question, without addresses in it. "
            ++ askForSources
        )
        (Decode.field "answer" Decode.string
            |> Decode.map String.trim
            |> Decode.andThen
                (\answer ->
                    if String.isEmpty answer then
                        Decode.fail "the answer is empty"

                    else
                        Decode.succeed answer
                )
        )


{-| A question that is answered with rows. At most 100.
-}
table : String -> Columns row -> Question (Table row)
table question columns =
    Question
        (question
            ++ "\n\nAnswer with one JSON object and nothing else: {\"rows\": [...], \"sources\": [...]}. Each row is an object with these keys:\n"
            ++ Columns.describe columns
            ++ "\nWrite null for a value you did not find, never a guess. At most 100 rows. "
            ++ askForSources
        )
        (Decode.field "rows" (Decode.list Decode.value)
            |> Decode.map (List.foldr (sortRow (Columns.decoder columns)) { rows = [], incomplete = [] })
        )


{-| The rows of an answer. A row without a value that its type needs is in `incomplete`, so that a gap is seen and never
filled with a guess. Use the `maybe` columns to accept it.
-}
type alias Table row =
    { rows : List row
    , incomplete : List Decode.Value
    }


sortRow : Decoder row -> Decode.Value -> Table row -> Table row
sortRow rowDecoder value sorted =
    case Decode.decodeValue rowDecoder value of
        Ok good ->
            { sorted | rows = good :: sorted.rows }

        Err _ ->
            { sorted | incomplete = value :: sorted.incomplete }


askForSources : String
askForSources =
    "sources: the addresses of the pages with these facts."


{-| Read what the language model wrote as the answer to a question. `ask` and `check` do this for you; it is here for
your tests.

    Automatio.decode (Automatio.words "...") "{\"answer\": \"2018\", \"sources\": []}"
        == Ok { value = "2018", sources = [], credits = 0 }

-}
decode : Question a -> String -> Result Decode.Error (Answer a)
decode (Question _ valueDecoder) written =
    Decode.decodeString
        (Decode.map2 (\value sources -> { value = value, sources = sources, credits = 0 })
            valueDecoder
            (Decode.oneOf [ Decode.field "sources" (Decode.list Decode.value), Decode.succeed [] ]
                |> Decode.map (List.filterMap (Decode.decodeValue Decode.string >> Result.toMaybe) >> List.filter isAddress)
            )
        )
        (jsonIn written)


{-| The JSON object in a text, also when words or a code fence stand around it.
-}
jsonIn : String -> String
jsonIn written =
    case ( List.head (String.indexes "{" written), List.head (List.reverse (String.indexes "}" written)) ) of
        ( Just first, Just last ) ->
            String.slice first (last + 1) written

        _ ->
            written


isAddress : String -> Bool
isAddress address =
    (String.startsWith "https://" address || String.startsWith "http://" address)
        && not (String.any (\char -> char == ' ' || char == '\n' || char == '"') address)



-- ASK


{-| `sources` are the pages behind the answer, as the language model named them. `credits` is what the answer cost.
-}
type alias Answer a =
    { value : a
    , sources : List String
    , credits : Float
    }


{-| Ask, look every four seconds, and give up after ten minutes. Short breaks of the connection do no harm.
-}
ask : Client -> Question a -> Task Error (Answer a)
ask to question =
    start to question |> Task.andThen (wait to 150 0)


wait : Client -> Int -> Int -> Job a -> Task Error (Answer a)
wait to looks misses job =
    if looks <= 0 then
        Task.fail (TakesLong (jobId job))

    else
        Process.sleep 4000
            |> Task.andThen (\_ -> check to job |> Task.map Ok |> Task.onError (Err >> Task.succeed))
            |> Task.andThen
                (\result ->
                    case result of
                        Ok (Done answer) ->
                            Task.succeed answer

                        Ok (Working _) ->
                            wait to (looks - 1) 0 job

                        Err problem ->
                            if misses < 5 && mayPass problem then
                                wait to (looks - 1) (misses + 1) job

                            else
                                Task.fail problem
                )


mayPass : Error -> Bool
mayPass problem =
    case problem of
        Unreachable ->
            True

        Refused status _ ->
            status == 429 || status >= 500

        _ ->
            False


{-| A question on its way.
-}
type Job a
    = Job String (Question a)


{-| Keep this to come back later.
-}
jobId : Job a -> String
jobId (Job id _) =
    id


{-| A question that was asked before. Give the same question that started it, it knows how to read the answer.
-}
jobFromId : Question a -> String -> Job a
jobFromId question id =
    Job id question


{-| `Working` has the credits used so far.
-}
type Progress a
    = Working Float
    | Done (Answer a)


{-| Ask and do not wait.
-}
start : Client -> Question a -> Task Error (Job a)
start to ((Question goal _) as question) =
    Time.now
        |> Task.andThen
            (\now ->
                request to
                    "POST"
                    "/agent"
                    (Http.jsonBody
                        (Encode.object
                            [ ( "goal", Encode.string goal )
                            , ( "idempotencyKey", Encode.string (idempotencyKey now goal) )
                            ]
                        )
                    )
                    (Decode.field "jobId" Decode.string)
            )
        |> Task.map (\id -> Job id question)


{-| The same question in the same millisecond is one question.
-}
idempotencyKey : Time.Posix -> String -> String
idempotencyKey now goal =
    let
        mix char sum =
            modBy 2147483647 (sum * 31 + Char.toCode char)
    in
    "elm-" ++ String.fromInt (Time.posixToMillis now) ++ "-" ++ String.fromInt (String.foldl mix 7 goal)


{-| Look whether the answer is there.
-}
check : Client -> Job a -> Task Error (Progress a)
check to (Job id question) =
    request to "GET" ("/agent/" ++ Url.percentEncode id) Http.emptyBody stateDecoder
        |> Task.andThen
            (\state ->
                case ( state.status, state.result ) of
                    ( "completed", Just written ) ->
                        case decode question written of
                            Ok answer ->
                                Task.succeed (Done { answer | credits = state.credits })

                            Err _ ->
                                Task.fail (OtherForm written)

                    ( "completed", Nothing ) ->
                        Task.fail (NoAnswer state.status)

                    ( "failed", _ ) ->
                        Task.fail (NoAnswer state.status)

                    ( "cancelled", _ ) ->
                        Task.fail (NoAnswer state.status)

                    ( "awaiting_input", _ ) ->
                        Task.fail (NoAnswer state.status)

                    _ ->
                        Task.succeed (Working state.credits)
            )


stateDecoder : Decoder { status : String, credits : Float, result : Maybe String }
stateDecoder =
    Decode.map3 (\status credits result -> { status = status, credits = credits, result = result })
        (Decode.field "status" Decode.string)
        (Decode.oneOf [ Decode.field "creditsSpent" Decode.float, Decode.succeed 0 ])
        (Decode.maybe (Decode.field "result" Decode.string))


request : Client -> String -> String -> Http.Body -> Decoder a -> Task Error a
request (Client to) method path body answerDecoder =
    Http.task
        { method = method
        , headers =
            case to.key of
                Just key ->
                    [ Http.header "Authorization" ("Bearer " ++ key) ]

                Nothing ->
                    []
        , url = to.server ++ path
        , body = body
        , resolver = Http.stringResolver (resolve answerDecoder)
        , timeout = Just 30000
        }


resolve : Decoder a -> Http.Response String -> Result Error a
resolve answerDecoder response =
    case response of
        Http.GoodStatus_ _ text ->
            Decode.decodeString answerDecoder text
                |> Result.mapError (\_ -> Refused 200 "The server did not answer like automatio.ai")

        Http.BadStatus_ { statusCode } text ->
            Err
                (Refused statusCode
                    (case ( statusCode, Decode.decodeString (Decode.field "error" Decode.string) text ) of
                        ( 401, _ ) ->
                            "automatio.ai does not know this API key"

                        ( _, Ok said ) ->
                            said

                        ( 402, _ ) ->
                            "The Automatio account has no credits left"

                        _ ->
                            "automatio.ai answered with status " ++ String.fromInt statusCode
                    )
                )

        _ ->
            Err Unreachable



-- ERRORS


{-|

  - `Unreachable`: no connection, or no reply within 30 seconds.
  - `Refused`: the HTTP status and why, for example 401 for an unknown key or 402 for an account without credits.
  - `NoAnswer`: the task ended without an answer. It carries the last state, `failed`, `cancelled`, or `awaiting_input`
    when the language model asks something back.
  - `OtherForm`: the language model wrote something that is not in the form of the question. It carries the text.
  - `TakesLong`: `ask` stopped waiting. The task goes on, `jobFromId` with this id and `check` find it.

-}
type Error
    = Unreachable
    | Refused Int String
    | NoAnswer String
    | OtherForm String
    | TakesLong String


{-| A sentence for people.
-}
errorToString : Error -> String
errorToString problem =
    case problem of
        Unreachable ->
            "automatio.ai could not be reached."

        Refused _ why ->
            why ++ "."

        NoAnswer "awaiting_input" ->
            "The language model asks something back. Answer it at automatio.ai."

        NoAnswer status ->
            "The task ended without an answer (" ++ status ++ ")."

        OtherForm _ ->
            "The answer has not the form that was asked for."

        TakesLong id ->
            "No answer after ten minutes. Task " ++ id ++ " goes on."
