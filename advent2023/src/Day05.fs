module Advent2023.Day05

open System.Text.RegularExpressions

type Range = { start: int; stop: int; length: int }

module Range =
    let fromStep start step = { start = start; stop = start + step; length = step }

let getSeeds line =
    let seeds = Regex.Matches(line, @"\d+")

    if seeds.Count > 0 then
        [ for x in seeds -> int x.Value ]
    else
        failwith "must have seeds"



let solve1 (input: string) : int =
    let _ = Input.lines input
    0

let solve2 (input: string) : int =
    let _ = Input.lines input
    0
