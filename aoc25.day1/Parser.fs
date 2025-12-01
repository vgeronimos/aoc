module aoc25.day1.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let direction =
    character
    |> choose (function
        | 'L' -> Some Left
        | 'R' -> Some Right
        | _ -> None)

let instruction =
    combine direction number
    |> map (fun (dir, num) -> { direction = dir; count = num })

let inputParser =
    separatedList newline instruction
