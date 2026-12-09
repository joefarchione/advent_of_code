module Advent2026.Day09

open Google.OrTools.Sat

let U, D, L, R = (-1, 0), (1, 0), (0, -1), (0, 1)

let shapes = [
    '|', set [ U; D ], 2L
    '-', set [ L; R ], 3L
    'F', set [ D; R ], 5L
    '7', set [ D; L ], 7L
    'L', set [ U; R ], 11L
    'J', set [ U; L ], 13L
]

type Board = Map<Point, Set<Point>>

let parse (input: string) : Board =
    let dirsOf ch =
        match ch with
        | '.' -> set [ U; D; L; R ]
        | '#' -> Set.empty
        | _ -> shapes |> List.pick (fun (c, ds, _) -> if c = ch then Some ds else None)

    Map.ofList [
        for r, line in Array.indexed (Input.lines input) do
            for c, ch in Seq.indexed line -> (r, c), dirsOf ch |> Set.map (Point.add (r, c))
    ]

let rec fixpoint f x =
    let y = f x
    if y = x then x else fixpoint f y

let revise (b: Board) p (cands: Set<Point>) =
    if cands.Count = 2 then
        cands
    else
        let cands = cands |> Set.filter (fun q -> b.TryFind q |> Option.exists (Set.contains p))
        let decided = cands |> Set.filter (fun q -> b[q].Count = 2)
        if decided.Count = 2 then decided else cands

let propagate: Board -> Board = fixpoint (fun b -> b |> Map.map (revise b))

let score (b: Board) =
    b
    |> Map.toList
    |> List.sumBy (fun ((r, c) as p, cands) ->
        let ds = cands |> Set.map (fun q -> Point.sub q p)

        match shapes |> List.tryFind (fun (_, ds', _) -> ds = ds') with
        | Some(_, _, cost) -> cost * (1L + int64 r + 1000L * int64 c)
        | None -> 0L)

let solve1 (input: string) : int64 = input |> parse |> propagate |> score

let solve2 (input: string) : int64 =
    let b = input |> parse |> propagate
    let cells = b |> Map.filter (fun _ cands -> not cands.IsEmpty) |> Map.keys |> List.ofSeq
    let index = cells |> List.mapi (fun i p -> p, i) |> Map.ofList

    let model = CpModel()
    let circuit = model.AddCircuit()

    let arcs = [
        for p in cells do
            for q in b[p] do
                if p < q && b[q].Contains p then
                    let pq, qp = model.NewBoolVar "", model.NewBoolVar ""
                    circuit.AddArc(index[p], index[q], pq).AddArc(index[q], index[p], qp) |> ignore

                    if b[p].Count = 2 || b[q].Count = 2 then
                        model.AddExactlyOne [ pq; qp ] |> ignore

                    (p, q), (pq, qp)
    ]

    let solver = new CpSolver()
    // One search thread: the default parallel search sometimes takes ~30s instead of ~1.3s here
    solver.StringParameters <- "num_workers:1"

    match solver.Solve model with
    | CpSolverStatus.Optimal
    | CpSolverStatus.Feasible ->
        arcs
        |> List.filter (fun (_, (pq, qp)) -> solver.BooleanValue pq || solver.BooleanValue qp)
        |> List.collect (fun ((p, q), _) -> [ p, q; q, p ])
        |> List.groupBy fst
        |> List.map (fun (p, links) -> p, links |> List.map snd |> set)
        |> Map.ofList
        |> score
    | status -> failwithf "no loop found (%A)" status
