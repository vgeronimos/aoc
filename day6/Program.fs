open System.IO
open Vass.Stuff
open day6.Domain

let races =
    match (
        File.ReadAllText "input.txt"
        |> Parser.parse day6.Parser.inputParser) with
    | Some stuff -> stuff
    | None -> raise (exn("could not read input"))

let part1 =
    races
    |> List.map fasterCombinations
    |> List.reduce (*)
printfn $"Part 1 output: %A{part1}"
