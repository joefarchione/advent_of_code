module Advent2023.Day02

open System.Text.RegularExpressions

let parseRound input =
    let m = Regex.Matches(input, @"(\d+)\s+(\w+)")

    if m.Count > 0 then
        [ for x in m -> int x.Groups.[1].Value, x.Groups.[2].Value ]
    else
        failwith "Didn't parse"


let bag = Map [ "red", 12; "green", 13; "blue", 14 ]

let parseGame (line: string) =
    line.Split [| ';'; ':' |]
    |> fun s -> s[1..]
    |> Array.map parseRound
    |> Array.toList

let isValid (game: (int * string) list list) =
    List.forall (fun round -> List.forall (fun (number, color) -> number <= Map.find color bag) round) game

let maxCubes (game: (int * string) list list) =
    game
    |> List.concat
    |> List.groupBy (fun (_, color) -> color)
    |> List.map (fun (color, draws) -> List.max (List.map fst draws), color)
    |> List.map fst
    |> List.fold (fun a b -> a * b) 1

let solve1 (input: string) : int =
    Input.lines input
    |> Array.map parseGame
    |> Array.indexed
    |> Array.map (fun (ii, game) -> ii + 1, game)
    |> Array.filter (fun (_, game) -> isValid game)
    |> Array.sumBy fst

let solve2 (input: string) : int =
    Input.lines input |> Array.map parseGame |> Array.map maxCubes |> Array.sum
