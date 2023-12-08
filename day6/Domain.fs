module day6.Domain

[<Measure>] type ms
[<Measure>] type mm

type Race = {
    time: int<ms>
    distance: int<mm>
}

let distance raceTime holdTime =
    let acceleration = 1<mm/ms/ms>
    let velocity = acceleration * holdTime
    velocity * (raceTime - holdTime)

let fasterCombinations race =
    [ 0 .. race.time * 1<1/ms> ]
    |> List.map (((*) 1<ms>) >> distance race.time)
    |> List.filter ((<) race.distance)
    |> List.length
