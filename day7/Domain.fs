module day7.Domain

type Card =
    | Two = 2
    | Three = 3
    | Four = 4
    | Five = 5
    | Six = 6
    | Seven = 7
    | Eight = 8
    | Nine = 9
    | Ten = 10
    | Jack = 11
    | Queen = 12
    | King = 13
    | Ace = 14

type Hand = {
    cards: Card list
    bid: int64
}

type HandType =
    | Crap
    | OnePair
    | TwoPair
    | ThreeOfAKind
    | FullHouse
    | FourOfAKind
    | FiveOfAKind

let handType hand =
    let counts =
        hand.cards
        |> List.fold (fun acc card ->
            let count = (Map.tryFind card acc) |> Option.defaultValue 0
            acc |> Map.add card (1 + count)) Map.empty
    counts
    |> Map.fold (fun state _ count ->
        match state, count with
        | _, 5 -> FiveOfAKind
        | FiveOfAKind, _ -> FiveOfAKind
        | _, 4 -> FourOfAKind
        | FourOfAKind, _ -> FourOfAKind
        | OnePair, 3 -> FullHouse
        | ThreeOfAKind, 2 -> FullHouse
        | FullHouse, _ -> FullHouse
        | _, 3 -> ThreeOfAKind
        | OnePair, 2 -> TwoPair
        | Crap, 2 -> OnePair
        | x, _ -> x
        ) Crap

let compareHandType a b =
    let rank = function
        | Crap -> 1
        | OnePair -> 2
        | TwoPair -> 3
        | ThreeOfAKind -> 4
        | FullHouse -> 5
        | FourOfAKind -> 6
        | FiveOfAKind -> 7

    (rank b) - (rank a)

let bestOf a b =
    let comparison = compareHandType a b
    if comparison < 0
    then a
    else b

let compareHand a b =
    let comparison = compareHandType (handType a) (handType b)
    if comparison <> 0
    then comparison
    else
        (List.zip a.cards b.cards)
        |> List.tryPick (fun (cardA, cardB) -> if cardA = cardB then None else Some (int(cardB) - int(cardA)))
        |> Option.defaultValue 0
