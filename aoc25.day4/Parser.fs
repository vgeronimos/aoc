module aoc25.day4.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let cell =
    literalMap (Map.ofList [
        "@", Paper
        ".", Nothing
    ])

let inputParser =
    cell
    |> list
    |> filter (fun l -> (List.length l) > 0)
    |> separatedSeq newline
    |> map Grid.ofSeqs
