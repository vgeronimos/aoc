module aoc26.day2.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let waypoint =
    Map.ofArray [|
        "r", Red
        "o", Orange
        "y", Yellow
        "g", Green
        "b", Blue
        "v", Violet
    |]
    |> literalMap

let inputParser =
    waypoint |> list
