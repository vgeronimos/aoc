module aoc26.day3.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Terrain =
    | Ground
    | Tree

let isTreeSquare (input: Terrain grid) (row, col) size =
    if input.TryGetCell(row, col) <> Some Tree then
        0L
    else
        let row' = row + size
        let col' = col + size

        match (input.TryGetCell(row, col'), input.TryGetCell(row', col), input.TryGetCell(row', col')) with
        | Some Tree, Some Tree, Some Tree -> 1
        | _ -> 0

let squareCount (input: Terrain grid) (row, col) =
    seq { 1 .. input.Rows - row - 1 }
    |> Seq.map (isTreeSquare input (row, col))
    |> Seq.fold (+) 0L

let debugSolver (input: Terrain grid) (row, col) (sizeA, sizeB) a b c d =
    let a' = input.TryGetCell a
    let b' = input.TryGetCell b
    let c' = input.TryGetCell c
    let d' = input.TryGetCell d

    match (a', b', c', d') with
    | Some a'', Some b'', Some c'', Some d'' ->
        let debugGrid =
            seq {
                for row' in 0 .. input.Rows - 1 ->
                    seq {
                        for col' in 0 .. input.Columns - 1 ->
                            let rc = row', col'

                            match a = rc, b = rc, c = rc, d = rc with
                            | true, false, false, false -> if a'' = Tree then "A" else "a"
                            | false, true, false, false -> if b'' = Tree then "B" else "b"
                            | false, false, true, false -> if c'' = Tree then "C" else "c"
                            | false, false, false, true -> if d'' = Tree then "D" else "d"
                            | _ -> "."
                    }
                    |> String.concat ""
            }
            |> Seq.mapi (fun r s ->
                s
                + " | "
                + (input[r, 0..]
                   |> Seq.map (function
                       | Tree -> "#"
                       | Ground -> ".")
                   |> String.concat ""))
            |> String.concat "\n"

        printf $"Testing pattern at %d{row},%d{col} with sizes %d{sizeA},%d{sizeB}:\n%s{debugGrid}\n"
    | _ -> ()

let isTreeAngledSquare (input: Terrain grid) (row, col) (sizeA, sizeB) =
    let a = row, col
    let b = ((fst a) + sizeA), ((snd a) + sizeB)
    let c = ((fst b) - sizeB), ((snd b) + sizeA)
    let d = ((fst c) - sizeA), ((snd c) - sizeB)

    match input.TryGetCell a with
    | Some Tree ->
        //debugSolver input (row,col) (sizeA, sizeB) a b c d
        match input.TryGetCell b with
        | Some Tree ->
            match input.TryGetCell c with
            | Some Tree ->
                match input.TryGetCell d with
                | Some Tree -> 1L
                | _ -> 0
            | _ -> 0
        | _ -> 0
    | _ -> 0

let angledSquareCount (input: Terrain grid) (row, col) =
    seq { 1 .. input.Rows }
    |> Seq.collect (fun sizeR -> seq { for sizeC in 0 .. sizeR - 1 -> (sizeR - sizeC, sizeC) })
    |> Seq.map (isTreeAngledSquare input (row, col))
    |> Seq.fold (+) 0L

let part1 input =
    input
    |> Grid.foldi
        (fun acc tile (row, col) ->
            match tile with
            | Ground -> acc
            | Tree -> acc + (squareCount input (row, col)))
        0L
    |> Some

let part2 input =
    input
    |> Grid.foldi
        (fun acc tile (row, col) ->
            match tile with
            | Ground -> acc
            | Tree -> acc + (angledSquareCount input (row, col)))
        0L
    |> Some
