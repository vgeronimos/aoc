namespace Vass.Stuff

open System

type 'a ParseFunc = string * int -> ('a * int) option

module Parser =
    let parse<'a> (parser: 'a ParseFunc) input =
        match parser (input, 0) with
        | Some (result, _) -> Some result
        | None -> None

    let map<'a, 'b> (mapper: 'a -> 'b) (parser: 'a ParseFunc): 'b ParseFunc =
        fun (input, index) ->
            parser (input, index)
            |> Option.map (fun (output, index) -> (mapper output), index)

    let oneOf<'a> (parsers: 'a ParseFunc seq): 'a ParseFunc =
        fun (input, index) ->
            parsers
            |> Seq.choose (fun parser -> parser (input, index))
            |> Seq.tryHead

    let optional<'a> parser: 'a option ParseFunc =
        oneOf [
            parser |> map Some
            fun (_, index) -> Some (None, index)
        ]

    let seq<'a> (parser: 'a ParseFunc): 'a seq ParseFunc =
        fun (input, index) ->
            let rec getMatches index (acc: 'a seq) =
                match parser (input, index) with
                | Some (a, index) -> getMatches index (Seq.append acc [a])
                | None -> Some (acc, index)

            getMatches index []

    let combine<'a, 'b> (parserA: 'a ParseFunc) (parserB: 'b ParseFunc): ('a * 'b) ParseFunc =
        fun (input, index) ->
            match parserA (input, index) with
            | Some (a, index) ->
                match parserB (input, index) with
                | Some (b, index) -> Some ((a, b), index)
                | _ -> None
            | _ -> None

    let combine3<'a, 'b, 'c> (parserA: 'a ParseFunc) (parserB: 'b ParseFunc) (parserC: 'c ParseFunc): ('a * 'b * 'c) ParseFunc =
        fun (input, index) ->
            match parserA (input, index) with
            | Some (a, index) ->
                match parserB (input, index) with
                | Some (b, index) ->
                    match parserC (input, index) with
                    | Some (c, index) -> Some ((a, b, c), index)
                    | _ -> None
                | _ -> None
            | _ -> None

    let combine4<'a, 'b, 'c, 'd> (parserA: 'a ParseFunc) (parserB: 'b ParseFunc) (parserC: 'c ParseFunc) (parserD: 'd ParseFunc): ('a * 'b * 'c * 'd) ParseFunc =
        fun (input, index) ->
            match parserA (input, index) with
            | Some (a, index) ->
                match parserB (input, index) with
                | Some (b, index) ->
                    match parserC (input, index) with
                    | Some (c, index) ->
                        match parserD (input, index) with
                        | Some (d, index) -> Some ((a, b, c, d), index)
                        | _ -> None
                    | _ -> None
                | _ -> None
            | _ -> None

    let combine5<'a, 'b, 'c, 'd, 'e> (parserA: 'a ParseFunc) (parserB: 'b ParseFunc) (parserC: 'c ParseFunc) (parserD: 'd ParseFunc) (parserE: 'e ParseFunc): ('a * 'b * 'c * 'd * 'e) ParseFunc =
        fun (input, index) ->
            match parserA (input, index) with
            | Some (a, index) ->
                match parserB (input, index) with
                | Some (b, index) ->
                    match parserC (input, index) with
                    | Some (c, index) ->
                        match parserD (input, index) with
                        | Some (d, index) ->
                            match parserE (input, index) with
                            | Some (e, index) -> Some ((a, b, c, d, e), index)
                            | _ -> None
                        | _ -> None
                    | _ -> None
                | _ -> None
            | _ -> None

    let literal (s: string): string ParseFunc =
        let length = s.Length

        fun (input, index) ->
            if input.Substring(index).StartsWith(s)
            then Some (s, index + length)
            else None


    let number: int ParseFunc =
        fun (input, index) ->
            let n, count = input
                         |> Seq.skip index
                         |> Seq.takeWhile (fun x -> '0' <= x && x <= '9')
                         |> Seq.fold (fun (acc, count) n -> (acc * 10 + int(n - '0'), count + 1)) (0, 0)
            if count = 0
            then None
            else Some (n, index + count)

    let number64: int64 ParseFunc =
        fun (input, index) ->
            let n, count = input
                         |> Seq.skip index
                         |> Seq.takeWhile (fun x -> '0' <= x && x <= '9')
                         |> Seq.fold (fun (acc, count) n -> (acc * 10L + int64(n - '0'), count + 1)) (int64(0), 0)
            if count = 0
            then None
            else Some (n, index + count)

    let literalMap<'a> (inputMap: Map<string, 'a>): 'a ParseFunc =
        let parsers =
            inputMap
            |> Map.toSeq
            |> Seq.map (fun (k, v) -> literal k |> map (fun _ -> v))

        oneOf parsers

    let whitespace = seq (literal " ") |> map (fun _ -> ())
    let newline = (literal "\n") |> map (fun _ -> ())

    let separatedSeq<'a, 'sep> (separator: 'sep ParseFunc) (parser: 'a ParseFunc): 'a seq ParseFunc =
        let separatorParser = (combine3 whitespace separator whitespace)

        fun (input, index) ->
            let rec getMatches ((acc: 'a seq), index) =
                match parser (input, index) with
                | Some (a, index) ->
                    match separatorParser (input, index) with
                    | Some (_, index) -> getMatches ((Seq.append acc [a]), index)
                    | _ -> Some ((Seq.append acc [a]), index)
                | None -> Some (acc, index)

            getMatches ([], index)
