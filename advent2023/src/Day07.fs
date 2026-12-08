module Advent2023.Day07

let cardRankingsRegular =
    "23456789TJQKA".ToCharArray() |> Array.mapi (fun i r -> r, i) |> Map.ofArray

let cardRankingsWild = Map.add 'J' -1 cardRankingsRegular


let getHandTypeScore (grouped: int list) =
    let scoring =
        match grouped with
        | 5 :: _ -> 7
        | 4 :: _ -> 6
        | 3 :: 2 :: _ -> 5
        | 3 :: _ -> 4
        | 2 :: 2 :: _ -> 3
        | 2 :: _ -> 2
        | 1 :: _ -> 1
        | _ -> failwith "must be one of those hands"

    scoring

let scoreHand (hand: int array) =
    let grouped =
        hand
        |> Array.countBy id
        |> Array.map snd
        |> Array.sortDescending
        |> List.ofArray

    getHandTypeScore grouped


let scoreWildHand (hand: int array) =
    let numJokers = hand |> Array.filter (fun c -> c = -1) |> Array.length

    if numJokers = 5 || numJokers = 0 then
        scoreHand hand
    else
        let countsWithoutJokers =
            hand
            |> Array.filter (fun c -> c <> -1)
            |> Array.countBy id
            |> Array.map snd
            |> Array.sortDescending

        let newGroups =
            countsWithoutJokers
            |> Array.mapi (fun i count -> if i = 0 then count + numJokers else count)
            |> List.ofArray

        getHandTypeScore newGroups

let parseHandAndBid (cardRankings: Map<char, int>) (line: string) : int array * int =
    line.Split " "
    |> fun x -> x[0].ToCharArray() |> Array.map (fun c -> Map.find c cardRankings), int x.[1]


let solve1 (input: string) : int =
    Input.lines input
    |> Array.map (parseHandAndBid cardRankingsRegular)
    |> Array.map (fun (hand, bid) -> (scoreHand hand, hand), bid)
    |> Array.sortBy (fun ((score, hand), _) -> score, hand)
    |> Array.map snd
    |> Array.indexed
    |> Array.fold (fun a (i, bid) -> a + (i + 1) * bid) 0


let solve2 (input: string) : int =
    Input.lines input
    |> Array.map (parseHandAndBid cardRankingsWild)
    |> Array.map (fun (hand, bid) -> (scoreWildHand hand, hand), bid)
    |> Array.sortBy (fun ((score, hand), _) -> score, hand)
    |> Array.map snd
    |> Array.indexed
    |> Array.fold (fun a (i, bid) -> a + (i + 1) * bid) 0
