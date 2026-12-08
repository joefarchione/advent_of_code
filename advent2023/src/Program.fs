module Advent2023.Program

let private year = 2023

let private solve (day: int) (solve1: string -> 'a) (solve2: string -> 'b) =
    let input = Input.get year day
    let r1 = solve1 input
    let r2 = solve2 input
    printfn "Day%02d: (%A, %A)" day r1 r2

[<EntryPoint>]
let main _argv =
    solve 1 Day01.solve1 Day01.solve2
    solve 2 Day02.solve1 Day02.solve2
    solve 3 Day03.solve1 Day03.solve2
    solve 4 Day04.solve1 Day04.solve2
    solve 6 Day06.solve1 Day06.solve2
    solve 7 Day07.solve1 Day07.solve2
    solve 8 Day08.solve1 Day08.solve2
    solve 11 Day11.solve1 Day11.solve2
    solve 12 Day12.solve1 Day12.solve2
    solve 13 Day13.solve1 Day13.solve2
    solve 9 Day09.solve1 Day09.solve2
    solve 5 Day05.solve1 Day05.solve2
    solve 10 Day10.solve1 Day10.solve2
    solve 25 Day25.solve1 Day25.solve2
    solve 14 Day14.solve1 Day14.solve2
    solve 15 Day15.solve1 Day15.solve2
    solve 18 Day18.solve1 Day18.solve2
    solve 19 Day19.solve1 Day19.solve2
    solve 22 Day22.solve1 Day22.solve2
    0
