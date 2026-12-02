module aoc26.day1.Domain

open Vass.Stuff
open Vass.Stuff.Types

type ContainerId = int64

let sort input =
    input
    |> List.groupBy id
    |> List.sortBy (fun (_,items) -> List.length items)
    |> List.map fst

let part1 (input:ContainerId list) =
    input
    |> sort
    |> List.rev
    |> List.take 3
    |> List.fold (*) 1L
    |> Some

let part2 input =
    input
    |> sort
    |> List.take 3
    |> List.fold (*) 1L
    |> Some
