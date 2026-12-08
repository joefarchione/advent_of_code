module Advent2023.Day11

open System.Text.RegularExpressions


let findGalaxies input =
    let lines = Input.lines input
    let nCols = lines.[0].Length

    let emptyGrid: Set<int * int> * (Set<int> * Set<int>) =
        Set.empty, (Set.empty, Set.ofList [ 0 .. nCols - 1 ])

    let grid =
        Input.lines input
        |> Array.indexed
        |> Array.fold
            (fun (galaxies: Set<int * int>, (rows: Set<int>, cols: Set<int>)) (i, row) ->
                let matches = Regex.Matches(row, @"#") in

                if matches.Count > 0 then
                    let foundGalaxies = Set.ofList [ for x in matches -> i, x.Index ]
                    let foundCols = Set.map snd foundGalaxies
                    Set.union foundGalaxies galaxies, (rows, Set.difference cols foundCols)
                else
                    galaxies, (Set.add i rows, cols))
            emptyGrid

    grid

let findDistance expansionLength (mrows: Set<int>, mcols: Set<int>) (a: int, b: int) (x: int, y: int) =
    let a', x' = if a <= x then a, x else x, a
    let b', y' = if b <= y then b, y else y, b
    let rows, cols = [ a' + 1 .. x' ], [ b' + 1 .. y' ]

    let expand shouldExpand indexes =
        indexes
        |> List.map (fun i -> if Set.contains i shouldExpand then expansionLength else 1L)

    let countRows = expand mrows rows |> List.sum
    let countCols = expand mcols cols |> List.sum

    let distance = countRows + countCols
    distance


let solve1 (input: string) : int64 =
    let galaxies, (rows, cols) = findGalaxies input
    let pairs = Utils.nChoose2 galaxies

    pairs |> List.map (fun (a, b) -> findDistance 2L (rows, cols) a b) |> List.sum


let solve2 (input: string) : int64 =
    let galaxies, (rows, cols) = findGalaxies input
    let pairs = Utils.nChoose2 galaxies

    pairs
    |> List.map (fun (a, b) -> findDistance 1000000L (rows, cols) a b)
    |> List.sum
