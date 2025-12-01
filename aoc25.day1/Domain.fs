module aoc25.day1.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Direction =
    | Left
    | Right

type Instruction = { direction: Direction; count: int64 }

let part1 input =
    (50L, input)
    ||> Seq.scan (fun state instruction ->
        match instruction.direction with
        | Left -> (state - instruction.count) % 100L
        | Right -> (state + instruction.count) % 100L)
    |> Seq.where (fun x -> x = 0)
    |> Seq.length
    |> int64
    |> Some

let part2 input =
    ((50L, 0L), input)
    ||> Seq.fold (fun (position, counter) instruction ->
        match instruction.direction with
        | Left ->
            let newPos = (100L - position) % 100L + instruction.count
            let zeroClicks = newPos / 100L
            let nextPos = (100L - (newPos % 100L)) % 100L
            (nextPos, counter + zeroClicks)
        | Right ->
            let newPos = position + instruction.count
            let zeroClicks = newPos / 100L
            let nextPos = newPos % 100L
            (nextPos, counter + zeroClicks))
    |> snd
    |> Some
