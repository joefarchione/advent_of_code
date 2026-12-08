module Advent2023.Day10

open Utils

type Position = Point

type Direction =
    | North
    | South
    | East
    | West

let getConnectedDirections =
    function
    | '|' -> Set.ofList [ North; South ]
    | '-' -> Set.ofList [ East; West ]
    | 'L' -> Set.ofList [ North; East ]
    | 'J' -> Set.ofList [ North; West ]
    | '7' -> Set.ofList [ South; West ]
    | 'F' -> Set.ofList [ South; East ]
    | _ -> Set.empty

let move (a, b) =
    function
    | North -> a + 1, b
    | South -> a - 1, b
    | East -> a, b + 1
    | West -> a, b - 1


let possiblePoints (grid: char[,]) (a:int, b:int) =
    let c = grid.[a,b]
    let directions = getConnectedDirections c

    let connectedPoints =
        directions
        |> Set.map (move (a, b))
        |> Set.filter (Grid.isValidIndex grid)
        |> Set.filter (fun (x, y) ->
            let connections = getConnectedDirections grid.[x, y]
            Set.intersect directions connections |> Set.isEmpty |> not)

    if Set.count connectedPoints = 2 then
        Some connectedPoints
    else
        None

let solve grid = 
    let (a,b) = Grid.tryFindIndex2D 'S' grid |> _.Value
    let neighbors = Grid.getNeighbors (a,b) grid 

    let rec aux (x,y) = 
        let neighbors = Grid.possiblePoints grid (x,y)   in 






let solve1 (input: string) : int =
    let _ = Input.lines input
    0

let solve2 (input: string) : int =
    let _ = Input.lines input
    0
