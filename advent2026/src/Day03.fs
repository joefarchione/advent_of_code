module Advent2026.Day03


let read (target: char) (input: string) =
    Input.lines input
    |> Seq.indexed
    |> Seq.collect (fun (r, line) ->
        line
        |> Seq.indexed
        |> Seq.filter (snd >> (=) target)
        |> Seq.map (fun (c, _) -> (r, c)))
    |> Seq.toList

let countSquares (points: Point list) =
    let present = Set.ofList points

    points
    |> List.groupBy fst                                  // one group per row
    |> List.collect (fun (_, row) -> Utils.nChoose2 (Set.ofList row))
    |> List.filter (fun ((r, c1), (_, c2)) ->
        let d = c2 - c1                                  // top edge length
        present.Contains (r + d, c1) && present.Contains (r + d, c2))
    |> List.length

let countSquares2 (points: Point list) =
    let present = Set.ofList points

    Utils.nChoose2 present
    |> List.sumBy (fun (p1, p2) ->
        let side = Point.sub p2 p1
        [ Point.rotateCW side; Point.rotateCCW side ]
        |> List.filter (fun turn ->
            present.Contains (Point.add p1 turn) && present.Contains (Point.add p2 turn))
        |> List.length)
    |> fun total -> total / 4

let solve1 (input: string) : int =
    read '#' input
    |> countSquares

let solve2 (input: string) : int =
    read '#' input
    |> countSquares2
