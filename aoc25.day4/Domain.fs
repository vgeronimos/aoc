module aoc25.day4.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Cell =
    | Paper
    | Nothing

let surrounding (grid: Cell grid) x y =
    let xs = seq { for x' in x - 1 .. x + 1 do if x' >= 0 && x' < grid.Columns then yield x' }
    let ys = seq { for y' in y - 1 .. y + 1 do if y' >= 0 && y' < grid.Rows then yield y' }
    let surroundingCoords =
        Seq.allPairs xs ys |> Seq.filter (fun (x', y') -> x' <> x || y' <> y)

    surroundingCoords
    |> Seq.map (fun (x', y') ->
        match grid[x', y'] with
        | Paper -> 1
        | _ -> 0)
    |> Seq.sum

let movable grid x y = (surrounding grid x y) < 4

let count grid =
    grid
    |> Grid.foldi
        (fun state value (x, y) ->
            match value with
            | Paper -> state + 1L
            | _ -> state)
        0L

let removeMovablePaper grid =
    grid
    |> Grid.mapi (fun (x, y) value ->
        match value with
        | Paper -> if (movable grid x y) then Nothing else Paper
        | v -> v)

let part1 input =
    input
    |> Grid.foldi
        (fun state value (x, y) ->
            match value with
            | Paper -> if (movable input x y) then state + 1L else state
            | _ -> state)
        0L
    |> Some

let part2 input =
    let rec core initialGrid lastCount =
        let newGrid = removeMovablePaper initialGrid
        let newCount = count newGrid

        if lastCount = newCount
        then initialGrid
        else core newGrid newCount

    let initialCount = count input
    let allMovedGrid = core input 0
    let allMovedCount = count allMovedGrid

    Some (initialCount - allMovedCount)
