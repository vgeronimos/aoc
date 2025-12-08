module aoc25.day3.Parser

open System
open Vass.Stuff
open Vass.Stuff.Parser
open Domain
open aoc25.day3.Domain

let battery =
    character
    |> choose (function
        | c when '0' <= c && c <= '9' -> Some (int64 (c - '0'))
        | _ -> None)

let bank =
    battery
    |> list
    |> filter (fun b -> List.length b > 0)

let inputParser =
    separatedList newline bank
