module aoc26.day2.Domain

open System
open Vass.Stuff
open Vass.Stuff.Types

type Waypoint = Red | Orange | Yellow | Green | Blue | Violet

type Program = Waypoint list

let distanceTo currentWaypoint target =
    let waypoints = [| Red; Orange; Yellow; Green; Blue; Violet |]

    let current = Array.IndexOf (waypoints, currentWaypoint)
    let target = Array.IndexOf (waypoints, target)
    let target = if (target <= current) then target + (Array.length waypoints) else target
    target - current

let part1 (input: Program) =
    input
    |> List.fold (fun (currentWaypoint, sum) nextWaypoint -> (nextWaypoint, sum + (distanceTo currentWaypoint nextWaypoint))) (Red, 0)
    |> snd
    |> int64
    |> Some

let part2 input =
    let programSortOrder = [ Red; Violet; Blue; Green; Yellow; Orange ]
    let sortedProgram =
        programSortOrder
        |> List.collect (fun x -> input |> List.filter ((=) x))

    part1 sortedProgram
