module aoc25.day7.Domain

open Vass.Stuff
open Vass.Stuff.Types

type ActivationStatus = Idle | Active

type ManifoldCell =
    | Source
    | Splitter of ActivationStatus
    | EmptySpace

let sendBeam manifold =
    let rec core (manifold: ManifoldCell grid) beamColumns currentRow =
        if currentRow >= manifold.Rows
        then (manifold, beamColumns)
        else
            manifold.GetSlice(currentRow, None, None)
            |> Seq.mapi (fun i cell -> i, cell)
            |> Seq.fold (fun (manifold', beamColumns') (currentColumn, cell) ->
                match cell with
                | Source -> (manifold', List.updateAt currentColumn 1L beamColumns)
                | EmptySpace -> (manifold', beamColumns')
                | Splitter _ when beamColumns[currentColumn] > 0L ->
                    let manifold'' =
                        manifold'
                        |> Grid.change (currentRow, currentColumn) (Splitter Active)

                    let currentCount = beamColumns[currentColumn]

                    let leftCount = beamColumns'[currentColumn - 1]
                    let rightCount = beamColumns'[currentColumn + 1]

                    let beamColumns'' =
                        beamColumns'
                        |> List.updateAt (currentColumn - 1) (leftCount + currentCount)
                        |> List.updateAt (currentColumn + 0) 0L
                        |> List.updateAt (currentColumn + 1) (rightCount + currentCount)

                    (manifold'', beamColumns'')

                | Splitter _ -> (manifold', beamColumns')
                    ) (manifold, beamColumns)
            |> fun (manifold', beamColumns') ->
                core manifold' beamColumns' (currentRow + 1)

    core manifold (List.replicate manifold.Columns 0L) 0

let part1 input =
    input
    |> sendBeam
    |> fst
    |> Grid.fold (fun state cell ->
        match cell with
        | Splitter Active -> state + 1L
        | _ -> state) 0L
    |> Some

let part2 input =
    input
    |> sendBeam
    |> snd
    |> Seq.sum
    |> Some
