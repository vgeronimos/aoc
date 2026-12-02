module aoc26.day1.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let containerId = number

let inputParser : ContainerId list ParseFunc =
    separatedList newline containerId
