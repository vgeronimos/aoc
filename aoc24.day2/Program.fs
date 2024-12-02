open System.IO
open Vass.Stuff
open aoc24.day2.Domain

let solve file =
    printfn $"Solving file %s{file}..."

    let reports =
        match (File.ReadAllText file |> Parser.parse aoc24.day2.Parser.inputParser) with
        | Some stuff -> stuff
        | None -> raise (exn $"could not read %A{file}")

    let part1 =
        reports
        |> List.filter isSafe
        |> List.length

    printfn $"Part 1 output: %A{part1}"

    let part2 =
        reports
        |> List.filter isSafeEnough
        |> List.length

    printfn $"Part 2 output: %A{part2}"

solve "example.txt"
solve "input.txt"
