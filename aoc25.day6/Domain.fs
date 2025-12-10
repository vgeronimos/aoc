module aoc25.day6.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Operator =
    | Add
    | Multiply

type Number = int64 option list

type Element =
    | Number of Number
    | Operator of Operator

let readNumberHorizontally n =
    n
    |> List.fold (fun state v ->
        match v with
        | Some x -> state * 10L + x
        | None -> state) 0L

let part1 input =
    input
    |> Seq.map (fun (numbers: Number list, operator) ->
        match operator with
        | Add -> numbers |> List.fold (fun acc n -> acc + (readNumberHorizontally n)) 0L
        | Multiply -> numbers |> List.fold (fun acc n -> acc * (readNumberHorizontally n)) 1L)
    |> Seq.sum
    |> Some

let part2 input =
    None
