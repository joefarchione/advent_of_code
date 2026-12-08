module Advent2026.Day01


let solve1 (input: string) : int =
    Input.lines input
    |> Array.map int
    |> List.ofArray
    |> List.countBy id
    |> List.sortByDescending snd
    |> List.truncate 3 
    |> List.map (fst >> int)
    |> List.fold (*) 1

let solve2 (input: string) : int =
    Input.lines input
    |> Array.map int
    |> List.ofArray
    |> List.countBy id
    |> List.sortBy snd
    |> List.truncate 3 
    |> List.map (fst >> int)
    |> List.fold (*) 1

