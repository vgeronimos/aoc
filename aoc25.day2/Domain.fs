module aoc25.day2.Domain

open System
open Vass.Stuff
open Vass.Stuff.Types

type Range = int64 * int64

let invalidIds min max =
    let minStr = min.ToString()
    let start = if minStr.Length = 1 then 1L else minStr.Substring(0, minStr.Length / 2) |> int64

    start
    |> Seq.unfold (fun current ->
        let id = Int64.Parse (current.ToString() + current.ToString())

        if id > max then
            None
        elif id < min then
            Some (None, current + 1L)
        else
            Some (Some id, current + 1L))
    |> Seq.choose id

let invaliderIds min max =
    (1L, 2)
    |> Seq.unfold (fun (current, dupCount) ->
        let id = Int64.Parse (String.replicate dupCount (current.ToString()))

        if id > max && dupCount = 2 then
            None
        elif id > max then
            Some (None, (current + 1L, 2))
        elif id < min then
            Some (None, (current, dupCount + 1))
        else
            Some (Some id, (current, dupCount + 1)))
    |> Seq.choose id

let part1 input =
    input
    |> Seq.map (fun (min, max) -> invalidIds min max)
    |> Seq.concat
    |> Seq.sum
    |> Some

let part2 input =
    input
    |> Seq.map (fun (min, max) -> invaliderIds min max)
    |> Seq.concat
    |> Seq.distinct
    |> Seq.sum
    |> Some
