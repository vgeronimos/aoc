module aoc26.day4.Domain

open Vass.Stuff
open Vass.Stuff.Grid
open Vass.Stuff.Types

type BarcodeColour =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

type CorruptedBarcode = BarcodeColour option list

type PossibleColour =
    | Anything
    | Single of BarcodeColour
    | Conflict

let isSelfSimilar (cbc: CorruptedBarcode) period =
    let getPossibleColour =
        List.fold
            (fun acc (_, c) ->
                match acc, c with
                | x, None -> x
                | Anything, Some c -> Single c
                | Single a, Some b when a = b -> Single a
                | _, _ -> Conflict)
            Anything

    let partLists =
        cbc
        |> List.indexed
        |> List.groupBy (fun (i, _) -> i % period)
        |> List.map (snd >> getPossibleColour)

    partLists
    |> List.fold
        (fun acc pc ->
            acc
            |> Option.bind (fun acc' ->
                match pc with
                | Anything -> Some(List.append acc' [ Red ])
                | Single col -> Some(List.append acc' [ col ])
                | Conflict -> None))
        (Some [])

let part1 (input: CorruptedBarcode list) =
    input
    |> List.map (fun cbc -> seq { 1 .. (List.length input) } |> Seq.pick (isSelfSimilar cbc))
    |> List.fold (fun acc bcl -> acc + (List.length bcl)) 0
    |> int64
    |> Some

let part2 (input: CorruptedBarcode list) =
    input
    |> List.concat
    |> (fun cbc ->
        seq { 1 .. (List.length cbc) }
        |> Seq.pick (isSelfSimilar cbc)
        )
    |> List.length
    |> int64
    |> Some
