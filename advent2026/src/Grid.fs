module Advent2026.Grid

let getDimensions grid =
    Array2D.length1 grid, Array2D.length2 grid

let isValidIndex (arr: 'T[,]) (row, col) =
    row >= 0 && row < arr.GetLength 0 && col >= 0 && col < arr.GetLength 1

let getNeighbors (a, b) (g: 'T[,]) =
    [ a + 1, b; a - 1, b; a, b + 1; a + 1, b - 1 ] |> List.filter (isValidIndex g)

let tryFindIndex2D (target: 'T) (arr: 'T[,]) =
    let mutable result = None
    let rows = arr.GetLength(0)
    let cols = arr.GetLength(1)
    let mutable r = 0

    while r < rows && Option.isNone result do
        let mutable c = 0

        while c < cols && Option.isNone result do
            if arr.[r, c] = target then
                result <- Some(r, c)

            c <- c + 1

        r <- r + 1

    result

/// Rotate a grid 90 degrees clockwise
let rotateCW (grid: 'T[,]) =
    let rows, cols = getDimensions grid
    Array2D.init cols rows (fun r c -> grid[rows - 1 - c, r])

/// Mirror a grid left-to-right
let flip (grid: 'T[,]) =
    let rows, cols = getDimensions grid
    Array2D.init rows cols (fun r c -> grid[r, cols - 1 - c])

/// All 8 rotations and reflections of a grid
let orientations (grid: 'T[,]) =
    let rotations = List.scan (fun g _ -> rotateCW g) grid [ 1..3 ]
    rotations @ List.map flip rotations
