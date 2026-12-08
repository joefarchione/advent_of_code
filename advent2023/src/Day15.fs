module Advent2023.Day15


let hash (s: string) =
    Array.fold (fun acc v -> (int v + acc) * 17 % 256) 0 (s.ToCharArray())

let solve1 (input: string) : int =
    Input.lines input
    |> Array.head
    |> (fun s -> s.Split ',')
    |> Array.fold (fun acc s -> acc + hash s) 0

let solve2 (input: string) : int =
    let _ = Input.lines input
    0
