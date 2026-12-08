module Advent2023.Day09


let extrapolateForwards (numbers: int list) =

    let rec aux (numbers: int list) (terminals: int list) : int =
        let deltas =
            numbers |> List.pairwise |> List.map (fun (current, next) -> next - current)

        if List.forall ((=) 0) deltas then
            List.fold (+) 0 terminals
        else
            aux deltas ((List.last deltas) :: terminals)

    aux numbers [ List.last numbers ]

let extrapolateBackwards (numbers: int list) =

    let rec aux (numbers: int list) (heads: int list) : int =
        let deltas =
            numbers |> List.pairwise |> List.map (fun (current, next) -> next - current)

        if List.forall ((=) 0) deltas then
            List.fold (fun acc v -> v - acc) 0 heads
        else
            aux deltas (List.head deltas :: heads)

    aux numbers [ List.head numbers ]



let solve1 (input: string) : int =
    Input.lines input
    |> Array.map (fun s -> s.Split " " |> Array.map int |> List.ofArray)
    |> Array.map extrapolateForwards
    |> Array.sum


let solve2 (input: string) : int =
    Input.lines input
    |> Array.map (fun s -> s.Split " " |> Array.map int |> List.ofArray)
    |> Array.map extrapolateBackwards
    |> Array.sum
