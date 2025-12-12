module aoc25.day11.Domain

open System.Reflection.Emit
open Vass.Stuff
open Vass.Stuff.Types

type Device = { Name: string; Outputs: string list }

type ResultCacheEntry = { PathCount: int64 }

let countPaths startName endName (devices: Map<string, Device>) =
    let rec core (queue: Device list) (result: Map<string, ResultCacheEntry>) =
        match queue with
        | [] -> result |> Map.find startName |> _.PathCount
        | currentNode :: queue' ->
            match result |> Map.tryFind currentNode.Name with
            | Some _ -> core queue' result
            | None ->
                let missing =
                    currentNode.Outputs
                    |> List.where (fun outputName -> result |> Map.containsKey outputName |> not)

                match missing with
                | [] ->
                    let paths =
                        currentNode.Outputs
                        |> Seq.map (fun n -> result |> Map.find n |> _.PathCount)
                        |> Seq.sum

                    let result' = result |> Map.add currentNode.Name { PathCount = paths }

                    core queue' result'
                | missingNames ->
                    let missingDevices = missingNames |> List.map (fun n -> devices |> Map.find n)

                    let queue' = List.concat [ queue'; missingDevices; [ currentNode ] ]
                    core queue' result

    let startDevice = devices |> Map.find startName
    core [ startDevice ] (Map.ofList [ endName, { PathCount = 1 } ])

let part1 input =
    let inputMap = input |> Seq.map (fun d -> (d.Name, d)) |> Map.ofSeq
    countPaths "you" "out" inputMap |> Some

let part2 input = None
