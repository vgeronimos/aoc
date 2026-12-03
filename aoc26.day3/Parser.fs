module aoc26.day3.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let terrain =
    Map.ofArray [|
        ".", Ground
        "#", Tree
    |]
    |> literalMap

let inputParser =
    let row = terrain |> seq |> filter (fun row -> List.length row > 0)

    separatedSeq newline row
    |> map Grid.ofSeqs
