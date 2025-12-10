module aoc25.day5.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Range = {
    Start: int64
    End: int64
}

type Ingredient = int64

type Database = Range list

let isFresh (database: Database) (ingredient: Ingredient) =
    database
    |> List.exists (fun range -> range.Start <= ingredient && ingredient <= range.End)

let merge a b =
    if a.Start <= b.Start && b.Start <= a.End
    then Some { Start = a.Start; End = max a.End b.End }
    elif b.Start <= a.Start && a.Start <= b.End
    then Some { Start = b.Start; End = max a.End b.End }
    else None

let mergeAll db =
    let rec core remaining output =
        match remaining with
        | [] -> output
        | [ range ] -> range :: output
        | range :: next :: rest ->
            match merge range next with
            | Some merged -> core (merged :: rest) output
            | None -> core (next :: rest) (range :: output)

    core (db |> List.sortBy _.Start) []

let part1 input =
    snd input
    |> Seq.filter (isFresh (fst input))
    |> Seq.length
    |> int64
    |> Some

let part2 input =
    fst input
    |> mergeAll
    |> Seq.fold (fun acc r -> acc + r.End - r.Start + 1L) 0L
    |> Some
