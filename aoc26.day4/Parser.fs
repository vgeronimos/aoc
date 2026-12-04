module aoc26.day4.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let corruptedBarcodeColour =
    Map.ofArray [|
        "r", Some Red
        "o", Some Orange
        "y", Some Yellow
        "g", Some Green
        "b", Some Blue
        "v", Some Violet
        "?", None
    |]
    |> literalMap

let corruptedBarcode =
    corruptedBarcodeColour |> seq |> filter (fun row -> List.length row > 0)

let inputParser =
    corruptedBarcode |> separatedList newline
