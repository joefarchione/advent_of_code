module Advent2026.Day06

let parse (input: string) =
    Input.lines input
    |> Array.collect (fun line ->
        let ids = Utils.Text.reMatches line @"\d+" |> Seq.map (fun m -> int m.Value) |> Seq.toArray
        ids.[1..] |> Array.collect (fun other -> [| ids.[0], other; other, ids.[0] |]))
    |> Array.groupBy fst
    |> Array.map (fun (light, pairs) -> light, Array.map snd pairs |> Set.ofArray)
    |> Map.ofArray

let rec peel (graph: Map<int, Set<int>>) (lights: Set<int>) =
    if lights.Count <= 1 then
        Seq.exactlyOne lights
    else
        lights
        |> Set.filter (fun l -> (Set.intersect graph[l] lights).Count = 4)
        |> peel graph

let solve1 (input: string) =
    let graph = parse input
    graph.Keys |> Set.ofSeq |> peel graph

let distances (graph: Map<int, Set<int>>) (source: int) : Map<int, int> =
    let rec bfs frontier dist d =
        if Set.isEmpty frontier then
            dist
        else
            let dist = (dist, frontier) ||> Set.fold (fun dist light -> Map.add light d dist)

            let next =
                frontier
                |> Seq.collect (fun light -> graph[light])
                |> Set.ofSeq
                |> Set.filter (fun light -> not (Map.containsKey light dist))

            bfs next dist (d + 1)

    bfs (Set.singleton source) Map.empty 0

let layout (graph: Map<int, Set<int>>) : Map<int, Point> =
    let corners = graph |> Map.filter (fun _ neighbours -> neighbours.Count = 2) |> Map.keys |> List.ofSeq
    let a = List.head corners
    let fromA = distances graph a
    let b = corners |> List.filter ((<>) a) |> List.minBy (fun c -> fromA[c])
    let n = fromA[b]
    let fromB = distances graph b

    graph
    |> Map.map (fun light _ ->
        let y = (fromA[light] + fromB[light] - n) / 2
        fromA[light] - y, y)

let toGrid (positions: Map<int, Point>) : int[,] =
    let size = positions.Values |> Seq.map (fun (x, y) -> max x y) |> Seq.max |> (+) 1
    let grid = Array2D.zeroCreate size size

    for KeyValue(light, (x, y)) in positions do
        grid[x, y] <- light

    grid

let solve2 (input: string) : Point =
    let grid = parse input |> layout |> toGrid
    let anchors = [ 1, (47, 30); 2, (29, 59); 3, (56, 35) ]
    let anchorLight, anchorAt = List.head anchors

    Grid.orientations grid
    |> List.pick (fun g ->
        let find light = Grid.tryFindIndex2D light g |> Option.get
        let offset = Point.sub anchorAt (find anchorLight)
        let place light = Point.add (find light) offset

        if anchors |> List.forall (fun (light, target) -> place light = target) then
            Some(place 2026)
        else
            None)
