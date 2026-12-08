module Advent2026.Day05

open Advent2026.Utils.Text


let toOctal (n: int) = sprintf "%o" n |> int

let press (display: int) (button: string) =
    match button with
    | "[oct]" -> toOctal display
    | "[bksp]" -> display / 10
    | Re @"^\[\*(\d+)\]$" [ a ] -> display * int a
    | Re @"^\[/(\d+)\]$" [ a ] -> display / int a
    | Re @"^\[(\d+)->(\d+)\]$" [ a; b ] -> (string display).Replace(a, b) |> int
    | Re @"^\[(\d+)\]$" [ a ] -> if display = 0 then int a else int (string display + a)
    | _ -> failwithf "unknown button %s" button

let solve1 (input: string) : int =
    let buttons = input.Split(' ', System.StringSplitOptions.RemoveEmptyEntries)

    let pressAll (values: Set<int>) =
        values |> Seq.collect (fun v -> buttons |> Seq.map (press v)) |> Set.ofSeq

    [ 1..3 ]
    |> List.scan (fun values _ -> pressAll values) (Set.singleton 0)
    |> Set.unionMany
    |> Seq.sum

let solve2 (input: string) : int =
    let buttons = input.Split(' ', System.StringSplitOptions.RemoveEmptyEntries)

    // A press that would go past four digits does nothing
    let pressCapped display button =
        let next = press display button
        if next > 9999 then display else next

    let rec explore (seen: Set<int>) (frontier: Set<int>) =
        if Set.isEmpty frontier then
            seen
        else
            let next =
                frontier
                |> Seq.collect (fun v -> buttons |> Seq.map (pressCapped v))
                |> Set.ofSeq

            let fresh = Set.difference next seen
            explore (Set.union seen fresh) fresh

    explore (Set.singleton 0) (Set.singleton 0) |> Seq.sum
