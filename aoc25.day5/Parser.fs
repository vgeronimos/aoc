module aoc25.day5.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let range =
    combine3 number (literal "-") number
    |> map (fun (s, _, e) -> { Start = s; End = e })

let database =
    separatedList newline range

let ingredient =
    number

let ingredients =
    separatedList newline ingredient

let inputParser =
    combine3 database (seq newline) ingredients
    |> map (fun (db, _, is) -> db, is)
