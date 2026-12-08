module Advent2023.Day04

open System.Text.RegularExpressions

let matchNumbers input : Set<string> =
    let m = Regex.Matches(input, @"\d+")

    if m.Count > 0 then
        [ for x in m -> x.Value ] |> Set.ofList
    else
        failwith "must have numbers"

let scoreCard (cardString: string) =
    let numbers = cardString.Split(':').[1].Split '|' |> Array.map matchNumbers

    match numbers with
    | [| a; b |] -> Set.intersect a b |> Set.count |> (fun s -> 1 * pown 2 (s - 1))
    | _ -> failwith "parse two cards"

let scoreWinMoreCards (cardString: string) =
    let numbers = cardString.Split(':').[1].Split '|' |> Array.map matchNumbers

    match numbers with
    | [| a; b |] -> Set.intersect a b |> Set.count
    | _ -> failwith "parse two cards"

let solve1 (input: string) : int =
    Input.lines input |> Array.map scoreCard |> Array.sum

let solve2 (input: string) : int =
    let matches = Input.lines input |> Array.map scoreWinMoreCards
    let initialCounts = List.replicate matches.Length 1

    let finalCounts =
        matches
        |> Array.indexed
        |> Array.fold
            (fun (counts: int list) (idx, matches) ->
                if matches = 0 then
                    counts
                else
                    counts
                    |> List.mapi (fun i count ->
                        if i > idx && i <= idx + matches then
                            count + counts.[idx]
                        else
                            count))
            initialCounts

    List.sum finalCounts
