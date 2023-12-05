module day5.Domain

type TokenType =
    | Seed
    | Soil
    | Fertiliser
    | Water
    | Light
    | Temperature
    | Humidity
    | Location

type Seed = Seed of int64
type Soil = Soil of int64
type Fertiliser = Fertiliser of int64
type Water = Water of int64
type Light = Light of int64
type Temperature = Temperature of int64
type Humidity = Humidity of int64
type Location = Location of int64

type RangeMapEntry = {
    sourceStart: int64
    destinationStart: int64
    length: int64
}
type RangeMap = {
    source: TokenType
    destination: TokenType
    entries: RangeMapEntry list
}

let mapToRange rangeMap =
    fun sourceValue ->
        let mapEntry =
            rangeMap
            |> List.tryPick (fun entry ->
                let offset = sourceValue - entry.sourceStart
                if 0L <= offset && offset < entry.length
                then Some (entry, offset)
                else None)

        match mapEntry with
        | Some (entry, offset) -> entry.destinationStart + offset
        | None -> sourceValue

let createMapper source destination rangeMaps =
    let rangeMap = rangeMaps |> List.find (fun rm -> rm.source = source && rm.destination = destination)
    mapToRange rangeMap.entries
