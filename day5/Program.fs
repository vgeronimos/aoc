open System.IO
open Vass.Stuff
open day5.Domain

let seeds, rangeMaps =
    match (
        File.ReadAllText "input.txt"
        |> Parser.parse day5.Parser.inputParser) with
    | Some stuff -> stuff
    | None -> raise (exn("could not read input"))

let seedToSoil =
    let mapper = createMapper TokenType.Seed TokenType.Soil rangeMaps
    fun (Seed seed) -> Soil (mapper seed)
let soilToFertiliser =
    let mapper = createMapper TokenType.Soil TokenType.Fertiliser rangeMaps
    fun (Soil soil) -> Fertiliser (mapper soil)
let fertiliserToWater =
    let mapper = createMapper TokenType.Fertiliser TokenType.Water rangeMaps
    fun (Fertiliser soil) -> Water (mapper soil)
let waterToLight =
    let mapper = createMapper TokenType.Water TokenType.Light rangeMaps
    fun (Water soil) -> Light (mapper soil)
let lightToTemperature =
    let mapper = createMapper TokenType.Light TokenType.Temperature rangeMaps
    fun (Light soil) -> Temperature (mapper soil)
let temperatureToHumidity =
    let mapper = createMapper TokenType.Temperature TokenType.Humidity rangeMaps
    fun (Temperature soil) -> Humidity (mapper soil)
let humidityToLocation =
    let mapper = createMapper TokenType.Humidity TokenType.Location rangeMaps
    fun (Humidity soil) -> Location (mapper soil)


let part1 =
    seeds
    |> List.map (fun seed -> seed, seed |> (seedToSoil >> soilToFertiliser >> fertiliserToWater >> waterToLight >> lightToTemperature >> temperatureToHumidity >> humidityToLocation))
    |> List.minBy snd
    |> snd

printfn $"Part 1 output: %A{part1}"
