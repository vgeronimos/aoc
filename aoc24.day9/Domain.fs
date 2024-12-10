module aoc24.day9.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Block =
    | Empty
    | File of int64

type Node = {
    blockType: Block
    offset: int64
    length: int
}

let toDiskMap nodes =
    nodes
    |> List.map (fun node -> List.replicate node.length node.blockType)
    |> List.concat

let defrag nodes =
    let diskMap = toDiskMap nodes
    let size = List.length diskMap

    List.unfold (fun (front, back) ->
        if front >= size
        then None
        else if front >= back
        then Some (Empty, (front + 1, back))
        else
            let currentItem = diskMap |> List.item front
            match currentItem with
            | File _ -> Some (currentItem, (front + 1, back))
            | Empty ->
                let backIdx =
                    diskMap
                    |> List.truncate back
                    |> List.tryFindIndexBack (function
                        | File _ -> true
                        | Empty -> false)
                match backIdx with
                | Some i when i > front ->
                    let backFile = diskMap |> List.item i
                    Some (backFile, (front + 1, i))
                | _ -> Some (Empty, (front + 1, front))
                ) (0, size)

let lessCrappyDefrag nodes =
    let movableNodes size alreadyMoved =
        List.foldBack (fun node (movedSize, movedNodes) ->
            match node.blockType with
            | Empty -> (movedSize, movedNodes)
            | File f ->
                let fits = node.length <= (size - movedSize)
                let fileAlreadyMoved = alreadyMoved |> List.contains f

                if fileAlreadyMoved || not(fits)
                then (movedSize, movedNodes)
                else (movedSize + node.length, node :: movedNodes)
        ) nodes (0, [])
        |> (snd >> List.rev)

    nodes
    |> List.fold (fun (defragged: Node list, movedFiles: int64 list) (node: Node) ->
        match node.blockType with
        | File f ->
            let alreadyMoved = movedFiles |> List.contains f
            if alreadyMoved
            then ((List.append defragged [{ blockType = Empty; offset = node.offset; length = node.length }] ), movedFiles)
            else ((List.append defragged [node]), f :: movedFiles)
        | Empty ->
            let nodesToMove = movableNodes node.length movedFiles
            let movedFiles =
                nodesToMove
                |> List.choose (function
                    | { blockType = File f } -> Some f
                    | _ -> None)
                |> List.append movedFiles

            let leftoverSpace = node.length - (nodesToMove |> List.sumBy _.length)
            if leftoverSpace > 0
            then
                let emptyOffset = node.offset + int64 (node.length - leftoverSpace)
                let emptyNode = { blockType = Empty; offset = emptyOffset; length = leftoverSpace }
                let newNodes = List.append nodesToMove [emptyNode]
                ((List.append defragged newNodes), movedFiles)
            else
                ((List.append defragged nodesToMove), movedFiles)
    ) ([], [])
    |> fst

let checksum diskMap =
    diskMap
    |> Seq.mapi (fun i block ->
        match block with
        | File id -> (int64 i) * id
        | _ -> 0L)
    |> Seq.reduce (+)

let part1 input =
    defrag input
    |> checksum
    |> Some

let part2 input =
    lessCrappyDefrag input
    |> toDiskMap
    |> checksum
    |> Some
