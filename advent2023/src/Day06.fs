module Advent2023.Day06

open System.Text.RegularExpressions

let parseNumbers (line: string) =
    let m = Regex.Matches(line, @"\d+")

    if m.Count > 0 then
        [ for x in m -> float x.Value ]
    else
        failwith "must have numbers"

let parseOneNumber (line: string) : float =
    let m = Regex.Match(line, @"[\d\s]+") in

    if m.Success then
        String.filter (fun c -> c <> ' ') m.Value |> float
    else
        failwith "must have numbers"

let parseInputs (input: string array) =
    let times = parseNumbers input.[0]
    let distances = parseNumbers input.[1]
    let pairs = List.zip times distances
    pairs

let parseInputsKearnings (input: string array) =
    let time = parseOneNumber input.[0]
    let distance = parseOneNumber input.[1]
    time, distance

let beatsRecord totalTime distance holdTime =
    pown holdTime 2 - totalTime * holdTime + distance < 0L

let solution totalTime distance =
    let discriminant = totalTime ** 2.0 - 4.0 * (distance + 1.0) |> sqrt
    let minTime = (totalTime - discriminant) / 2.0 |> ceil
    let maxTime = (totalTime + discriminant) / 2.0 |> floor
    maxTime - minTime |> int |> (+) 1

let solve1 (input: string) : int =
    Input.lines input
    |> parseInputs
    |> List.map (fun (time, distance) ->
        let nHolds = solution time distance
        nHolds)
    |> List.fold (*) 1

let solve2 (input: string) : int =
    Input.lines input
    |> parseInputsKearnings
    |> fun (time, distance) ->
        let nHolds = solution time distance
        nHolds
