namespace Vass.Stuff

open System.IO

type SolveFunc<'a, 'b> = 'a -> 'b option

module Solver =

    let notDone _ = None

    let solve (inputParser: 'a ParseFunc) (part1Solver: SolveFunc<'a, 'b>) (part2Solver: SolveFunc<'a, 'c>) file =
        printfn $"Solving file %s{file}..."

        let parsedInput =
            match (File.ReadAllText file |> Parser.parse inputParser) with
            | Some stuff -> stuff
            | None -> raise (exn $"could not read %A{file}")

        let showResult (partNo: int) solver =
            match solver parsedInput with
            | Some x -> printfn $"Part {partNo} output: %A{x}"
            | None -> printfn $"Part {partNo} not implemented"

        showResult 1 part1Solver
        showResult 2 part2Solver

        printfn ""
