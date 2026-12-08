module Advent2023.Day25

open System.Text.RegularExpressions


let makeConnection a b = if a < b then (a, b) else (b, a)

let parseLine (line: string) =
    let m = Regex.Matches(line, "@\w{3}")

    if m.Count > 0 then
        let nodes = [ for x in m -> x.Value ]
        let parent = List.head nodes
        List.tail nodes |> List.map (makeConnection parent)
    else
        failwith "must have nodes"


let solve1 (input: string) : int =
    let _ = Input.lines input
    0

let solve2 (input: string) : int =
    let _ = Input.lines input
    0
