open System.IO
open Vass.Stuff
open day8.Domain

let solve file =
    printfn $"Solving file %s{file}..."

    let directions, nodeMap =
        match (File.ReadAllText file |> Parser.parse day8.Parser.inputParser) with
        | Some stuff -> stuff
        | None -> raise (exn ($"could not read %A{file}"))

    let path =
        directions
        |> followNodeMap nodeMap "AAA"
        |> Seq.takeWhile ((<>) (NodeName "ZZZ"))

    let part1 = Seq.length path

    printfn $"Part 1 output: %A{part1}"

    let part2 =
        "not finished"

    printfn $"Part 2 output: %A{part2}"

solve "example1.txt"
solve "example2.txt"
solve "input.txt"
