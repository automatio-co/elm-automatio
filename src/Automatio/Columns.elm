module Automatio.Columns exposing
    ( Columns, row
    , text, int, float, bool, oneOf
    , maybeText, maybeInt, maybeFloat, maybeBool, maybeOneOf
    , describe, decoder
    )

{-| Say once what the columns of a table are. The same value tells the language model what to look for and decodes what
comes back.

    type alias Planet =
        { name : String
        , moons : Int
        , distance : Maybe Float
        }

    planet : Columns Planet
    planet =
        row Planet
            |> text "name" ""
            |> int "moons" "confirmed moons"
            |> maybeFloat "distance" "mean distance from the sun in astronomical units"

Each column has a name and a hint. The hint says more than the name does, for example the unit. Leave it empty when the
name is enough.

@docs Columns, row


# Columns that every row has

@docs text, int, float, bool, oneOf


# Columns that may have gaps

The language model writes null for what it did not find.

@docs maybeText, maybeInt, maybeFloat, maybeBool, maybeOneOf


# For your own requests

@docs describe, decoder

-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode


{-| The columns of a table, and how a row becomes an `a`.
-}
type Columns a
    = Columns (List String) (Decoder a)


{-| Start with the function that makes a row, mostly the constructor of a record.
-}
row : a -> Columns a
row make =
    Columns [] (Decode.succeed make)


{-| -}
text : String -> String -> Columns (String -> b) -> Columns b
text =
    required "text" Decode.string


{-| A whole number.
-}
int : String -> String -> Columns (Int -> b) -> Columns b
int =
    required "whole number" Decode.int


{-| -}
float : String -> String -> Columns (Float -> b) -> Columns b
float =
    required "number" Decode.float


{-| -}
bool : String -> String -> Columns (Bool -> b) -> Columns b
bool =
    required "true or false" Decode.bool


{-| One of some words, each with its value.

    oneOf [ ( "rock", Rock ), ( "gas", Gas ) ] "kind" "what the planet is made of"

-}
oneOf : List ( String, value ) -> String -> String -> Columns (value -> b) -> Columns b
oneOf words =
    required (wordsKind words) (wordsDecoder words)


{-| -}
maybeText : String -> String -> Columns (Maybe String -> b) -> Columns b
maybeText =
    optional "text" Decode.string


{-| -}
maybeInt : String -> String -> Columns (Maybe Int -> b) -> Columns b
maybeInt =
    optional "whole number" Decode.int


{-| -}
maybeFloat : String -> String -> Columns (Maybe Float -> b) -> Columns b
maybeFloat =
    optional "number" Decode.float


{-| -}
maybeBool : String -> String -> Columns (Maybe Bool -> b) -> Columns b
maybeBool =
    optional "true or false" Decode.bool


{-| -}
maybeOneOf : List ( String, value ) -> String -> String -> Columns (Maybe value -> b) -> Columns b
maybeOneOf words =
    optional (wordsKind words) (wordsDecoder words)


{-| The columns in words, as the language model gets them.
-}
describe : Columns a -> String
describe (Columns lines _) =
    String.join "\n" (List.reverse lines)


{-| The decoder for one row.
-}
decoder : Columns a -> Decoder a
decoder (Columns _ rowDecoder) =
    rowDecoder


required : String -> Decoder value -> String -> String -> Columns (value -> b) -> Columns b
required kind valueDecoder name hint (Columns lines rest) =
    Columns (line kind name hint :: lines)
        (Decode.map2 (<|) rest (Decode.field name valueDecoder))


optional : String -> Decoder value -> String -> String -> Columns (Maybe value -> b) -> Columns b
optional kind valueDecoder name hint (Columns lines rest) =
    Columns ((line kind name hint ++ ", or null") :: lines)
        (Decode.map2 (<|) rest (gap name valueDecoder))


{-| Nothing for null and for a column that is not there, an error for a value of another kind.
-}
gap : String -> Decoder value -> Decoder (Maybe value)
gap name valueDecoder =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\found ->
                case found of
                    Nothing ->
                        Decode.succeed Nothing

                    Just _ ->
                        Decode.field name (Decode.nullable valueDecoder)
            )


line : String -> String -> String -> String
line kind name hint =
    "- "
        ++ quoted name
        ++ ": "
        ++ kind
        ++ (if String.isEmpty hint then
                ""

            else
                " (" ++ hint ++ ")"
           )


wordsKind : List ( String, value ) -> String
wordsKind words =
    "one of " ++ String.join ", " (List.map (Tuple.first >> quoted) words)


wordsDecoder : List ( String, value ) -> Decoder value
wordsDecoder words =
    Decode.string
        |> Decode.andThen
            (\word ->
                case List.filter (\( name, _ ) -> name == word) words of
                    ( _, value ) :: _ ->
                        Decode.succeed value

                    [] ->
                        Decode.fail (quoted word ++ " is not one of the words of this column")
            )


quoted : String -> String
quoted word =
    Encode.encode 0 (Encode.string word)
