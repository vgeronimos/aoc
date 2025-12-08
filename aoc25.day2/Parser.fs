module aoc25.day2.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let range =
    combine3 number (literal "-") number
    |> map (fun (a, _, b) -> Range (a, b))

let inputParser =
    separatedList (literal ",") range
