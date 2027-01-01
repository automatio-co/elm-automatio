# Automatio for Elm

Ask the web in plain words and decode the answer into your own types.

You say once what the columns of a table are. The same value tells a language model at [Automatio](https://automatio.ai) what to look for on the web, and decodes what comes back.

```elm
import Automatio
import Automatio.Columns as Columns
import Task

type alias Planet =
    { name : String
    , moons : Int
    , distance : Maybe Float
    }

planets : Automatio.Question (Automatio.Table Planet)
planets =
    Automatio.table "All eight planets of the solar system"
        (Columns.row Planet
            |> Columns.text "name" ""
            |> Columns.int "moons" "confirmed moons"
            |> Columns.maybeFloat "distance" "mean distance from the sun in astronomical units"
        )

type Msg
    = GotPlanets (Result Automatio.Error (Automatio.Answer (Automatio.Table Planet)))

getPlanets : String -> Cmd Msg
getPlanets key =
    Automatio.ask (Automatio.client key) planets
        |> Task.attempt GotPlanets
```

An answer has the `value`, the `sources` (addresses of pages, as the language model named them) and the `credits` it cost. For an answer in words use `Automatio.words "..."`.

There are no ports and no JavaScript. It runs in the browser and in a `Platform.worker`.

## Gaps are seen

The language model writes null for what it did not find. Use a `maybe` column to accept that. A row that lacks a value your type needs goes to `incomplete` beside the `rows`, and is never filled with a guess.

## Whose key

Everything in a web page can be read by its visitors, so never compile your own key into a page that others open.

- **A tool whose users have an account:** each of them types in a key of their own, `Automatio.client key`.
- **A page for everybody:** `Automatio.withServer "/api/automatio"` sends the questions to your own server, which adds the key and decides who may ask and how often.

Keys are made at [automatio.ai](https://automatio.ai/integrations?tab=api-keys), with **Agent runs** switched on. **Max credits per job** limits what one question can spend. An account is free to start with 1,000 credits, no card; paid plans start at $18 a month.

## Questions that take long

An answer takes from ten seconds to some minutes. `ask` waits up to ten. With `start` and `check` you show progress, and with `jobId` and `jobFromId` a question survives a closed page.

[The example](https://automatio-co.github.io/elm-automatio/) does this for a table of bridges ([source](https://github.com/automatio-co/elm-automatio/blob/main/examples/src/Main.elm)). Its first real answer, 134 credits, had the right spans for five bridges of Europe and left out a sixth that belongs among them, the High Coast Bridge in Sweden. That is how a language model fails: check what matters.

## Help

[Open an issue](https://github.com/automatio-co/elm-automatio/issues) or write to support@automatio.ai. The [API documentation](https://automatio.ai/api-docs) describes the two calls behind this package. Questions go to automatio.ai and nowhere else.

This package was written with the help of an AI coding tool (Claude Code). Its tests run with Elm 0.19.1, 0.19.3 and 0.19.4, also over real HTTP against a stand-in server.
