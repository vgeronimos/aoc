open Vass.Stuff
open aoc24.day3
open aoc24.day3.Domain

let part1 (tokens: Token seq) =
    tokens
    |> Seq.choose (function
        | Instruction (Mul (a, b)) -> Some (a * b)
        | _ -> None)
    |> Seq.sum
    |> Some

let part2 = Solver.notDone

let solve = Solver.solve Parser.inputParser part1 part2

solve "example.txt"
solve "input.txt"
