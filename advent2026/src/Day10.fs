module Advent2026.Day10

open System.Collections.Generic
open Google.OrTools.Graph

let parse (input: string) : char[,][] =
    (String.concat "\n" (Input.lines input)).Split "\n\n"
    |> Array.map (fun region -> region.Trim('\n').Split '\n' |> array2D)

let minInstructions (grid: char[,]) : int64 =
    let rows, cols = Grid.getDimensions grid
    let node (r, c) = r * cols + c
    let source, sink = rows * cols, rows * cols + 1

    let cells = Grid.points grid |> List.filter (fun p -> Grid.at grid p <> '#')
    let robots = cells |> List.filter (fun p -> Grid.at grid p = '@')
    let count = int64 robots.Length

    let flow = new MinCostFlow()
    let arc a b capacity cost = flow.AddArcWithCapacityAndUnitCost(a, b, capacity, cost) |> ignore

    for p in cells do
        match Grid.at grid p with
        | '@' -> arc source (node p) 1L 0L
        | 'S' -> arc (node p) sink 1L 0L
        | _ -> ()

        for q in Grid.getNeighbors p grid do
            if Grid.at grid q <> '#' then
                arc (node p) (node q) count 1L

    flow.SetNodeSupply(source, count)
    flow.SetNodeSupply(sink, -count)

    match flow.Solve() with
    | MinCostFlowBase.Status.OPTIMAL -> flow.OptimalCost()
    | status -> failwithf "robots can't all reach shelters (%A)" status

type Room =
    { Start: int
      Shelter: int
      Size: int
      Next: int[][]
      Prev: int[][][] }

let toRoom (grid: char[,]) (robot: Point) : Room =
    let isOpen p = Grid.at grid p <> '#'

    let rec flood seen frontier =
        match frontier with
        | [] -> seen
        | p :: rest when Set.contains p seen -> flood seen rest
        | p :: rest -> flood (Set.add p seen) ((Grid.getNeighbors p grid |> List.filter isOpen) @ rest)

    let cells = flood Set.empty [ robot ] |> Set.toArray
    let index = cells |> Array.mapi (fun i p -> p, i) |> Map.ofArray

    let only ch =
        match cells |> Array.filter (fun p -> Grid.at grid p = ch) with
        | [| p |] -> index[p]
        | found -> failwithf "expected one '%c' per room, found %d" ch found.Length

    let next =
        [| Point.north; Point.south; Point.west; Point.east |]
        |> Array.map (fun step -> cells |> Array.map (fun p -> index |> Map.tryFind (step p) |> Option.defaultValue index[p]))

    { Start = only '@'
      Shelter = only 'S'
      Size = cells.Length
      Next = next
      Prev = next |> Array.map (fun n -> Array.init cells.Length (fun i -> [| for j in 0 .. n.Length - 1 do if n[j] = i then j |])) }

let pairDistances (a: Room) (b: Room) : int[] =
    let dist = Array.create (a.Size * b.Size) -1
    let queue = Queue<int>()
    let goal = a.Shelter * b.Size + b.Shelter
    dist[goal] <- 0
    queue.Enqueue goal

    while queue.Count > 0 do
        let s = queue.Dequeue()

        for dir in 0..3 do
            for i in a.Prev[dir][s / b.Size] do
                for j in b.Prev[dir][s % b.Size] do
                    let t = i * b.Size + j

                    if dist[t] < 0 then
                        dist[t] <- dist[s] + 1
                        queue.Enqueue t

    dist

let minBroadcasts (grid: char[,]) : int64 =
    let rooms =
        Grid.points grid
        |> List.filter (fun p -> Grid.at grid p = '@')
        |> List.map (toRoom grid)
        |> List.distinct 
        |> List.toArray

    let pairs =
        [| for i in 0 .. rooms.Length - 1 do
               for j in min (i + 1) (rooms.Length - 1) .. rooms.Length - 1 do
                   struct (i, j, pairDistances rooms[i] rooms[j]) |]

    let bound (cells: int[]) =
        let mutable worst = 0

        for struct (i, j, dist) in pairs do
            let d = dist[cells[i] * rooms[j].Size + cells[j]]
            if d < 0 then worst <- -1
            elif worst >= 0 then worst <- max worst d

        if worst < 0 then ValueNone else ValueSome worst

    let encode (cells: int[]) =
        let mutable key = 0L
        for i in 0 .. cells.Length - 1 do
            key <- Checked.(+) (Checked.(*) key (int64 rooms[i].Size)) (int64 cells[i])
        key

    let best = Dictionary<int64, int>()
    let queue = PriorityQueue<struct (int[] * int), struct (int * int)>()

    let visit cells steps =
        let key = encode cells

        match best.TryGetValue key with
        | true, known when known <= steps -> ()
        | _ ->
            match bound cells with
            | ValueNone -> ()
            | ValueSome remaining ->
                best[key] <- steps
                queue.Enqueue(struct (cells, steps), struct (steps + remaining, remaining))

    let goal = rooms |> Array.map _.Shelter

    let rec search () =
        if queue.Count = 0 then
            failwith "robots can't all be sheltered at once"

        let struct (cells, steps) = queue.Dequeue()

        if cells = goal then
            int64 steps
        else
            if best[encode cells] = steps then
                for dir in 0..3 do
                    visit (Array.init cells.Length (fun i -> rooms[i].Next[dir][cells[i]])) (steps + 1)

            search ()

    visit (rooms |> Array.map _.Start) 0
    search ()

let solve (cost: char[,] -> int64) (input: string) : int64 =
    input |> parse |> Array.map cost |> Array.fold (fun a b -> Checked.(*) a b) 1L

let solve1 (input: string) : int64 = solve minInstructions input

let solve2 (input: string) : int64 = solve minBroadcasts input
