module Advent2026.Day02



let colors = [| 'r'; 'o'; 'y'; 'g'; 'b'; 'v' |] in 
let cycle = Seq.initInfinite (fun i -> colors.[i % 6])

let stepsTo (from: char) (target: char) =
    cycle
    |> Seq.skipWhile ((<>) from)
    |> Seq.tail
    |> Seq.findIndex ((=) target)
    |> (+) 1

let solve1 (input: string) : int =
    let program = Input.lines input |> Array.head |> Seq.toList

    program
    |> List.fold (fun (current, total) target -> target, total + stepsTo current target) ('r', 0)
    |> snd

let sort program =
    let sortOrder = Array.append colors.[1..] colors.[..0]
    program
    |> List.sortByDescending (fun c -> Array.findIndex ((=) c) sortOrder)

let solve2 (input: string) : int =
    let program = Input.lines input |> Array.head |> Seq.toList

    program
    |> sort
    |> List.fold (fun (current, total) target -> target, total + stepsTo current target) ('r', 0)
    |> snd
