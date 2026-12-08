module Advent2026.Day04


let minPeriod (code: string) =
    seq { 1 .. code.Length }
    |> Seq.find (fun p ->
        code
        |> Seq.indexed
        |> Seq.filter (snd >> (<>) '?')
        |> Seq.groupBy (fun (i, _) -> i % p)
        |> Seq.forall (fun (_, cs) -> cs |> Seq.map snd |> Seq.distinct |> Seq.length = 1))

let solve1 (input: string) =
    Input.lines input |> Array.sumBy minPeriod

let solve2 (input: string) =
    Input.lines input |> String.concat "" |> minPeriod
