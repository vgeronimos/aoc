module aoc25.day7.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let cell =
    literalMap (Map.ofList [
        ".", EmptySpace
        "S", Source
        "^", Splitter Idle
    ])

let inputParser =
    cell
    |> seq
    |> filter (fun x -> List.length x > 0)
    |> separatedSeq newline
    |> map Grid.ofSeqs
