module aoc25.day3.Domain

open Vass.Stuff
open Vass.Stuff.Types

type Battery = int64

type BatteryBank = Battery list

let batteryBankMaxJoltage (bank: BatteryBank) =
    let count = bank |> List.length
    let front = bank |> List.take (count - 1)
    let first = front |> List.indexed |> List.maxBy snd
    let second = bank |> List.indexed |> List.skip (1 + fst first) |> List.maxBy snd

    (snd first) * 10L + (snd second)

let genericBatteryBankMaxJoltage totalCount (bank: BatteryBank) =
    let rec core remaining accumulator (bank: BatteryBank) =
        if remaining = 0
        then accumulator
        else
            let count = bank |> List.length
            let first =
                bank
                |> List.indexed
                |> List.take (count - remaining + 1)
                |> List.maxBy snd

            core (remaining - 1) (accumulator * 10L + (snd first)) (bank |> List.skip (1 + fst first))

    core totalCount 0 bank

let part1 input =
    input
    |> List.map (genericBatteryBankMaxJoltage 2)
    |> List.sum
    |> Some

let part2 input =
    input
    |> List.map (genericBatteryBankMaxJoltage 12)
    |> List.sum
    |> Some
