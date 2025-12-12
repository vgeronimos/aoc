module aoc25.day11.Parser

open System
open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let deviceName =
    fun (input, index) ->
        input
        |> Seq.skip index
        |> Seq.takeWhile Char.IsAsciiLetterOrDigit
        |> Seq.fold (fun acc c -> $"{acc}{c}") ""
        |> function
            | "" -> None
            | str -> Some(str, index + str.Length)

let line =
    combine3 deviceName (literal ": ") (separatedList whitespace deviceName)
    |> map (fun (name, _, outputs) -> { Name = name; Outputs = outputs })

let inputParser = line |> separatedSeq newline
