module aoc25.day6.Parser

open Vass.Stuff
open Vass.Stuff.Parser
open Domain

let element =
    let upTo3Digits (input: string, index) =
        let rec core (input: string) index remaining digits =
            if remaining = 0
            then
                match digits with
                | [] -> None
                | d ->
                    printf $"%A{d}"
                    Some (Number d, index)
            else
                if index < input.Length
                then
                    match input.Chars(index) with
                    | c when '0' <= c && c <= '9' -> core input (index + 1) (remaining - 1) (List.append digits [ Some(int64(c - '0')) ])
                    | c when c = ' ' -> core input (index + 1) (remaining - 1) (List.append digits [ None ])
                    | _ -> core input index 0 digits
                else core input index 0 digits

        core input index 3 []

    let o = literalMap (Map.ofList [
        "+  ", Operator Add
        "+", Operator Add
        "*  ", Operator Multiply
        "*", Operator Multiply
    ])

    oneOf [o; upTo3Digits]

let inputParser =
    element
    |> separatedList (literal " ")
    |> filter (fun l -> List.length l > 0)
    |> separatedList newline
    |> map List.transpose
    |> map (List.map (fun row ->
        (row |> List.choose (function | Number n -> Some n | _ -> None)),
        (row |> List.tryPick (function | Operator o -> Some o | _ -> None)) |> Option.defaultWith (fun () -> Add) ))
