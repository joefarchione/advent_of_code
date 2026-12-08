module Advent2023.Day12


let solveRow (config: string) (groups: int list) =
    let count =
        Utils.memoizeRec (fun recurse (sIdx, gIdx) ->
            if gIdx = groups.Length then
                if sIdx >= config.Length || not (config.[sIdx..].Contains '#') then
                    1L
                else
                    0L
            elif sIdx >= config.Length then
                0L
            else
                let char = config.[sIdx]
                let mutable total = 0L

                if char = '.' || char = '?' then
                    total <- total + recurse (sIdx + 1, gIdx)

                if char = '#' || char = '?' then
                    let groupSize = groups.[gIdx]

                    let canFit =
                        sIdx + groupSize <= config.Length
                        && not (config.[sIdx .. sIdx + groupSize - 1].Contains '.')
                        && (sIdx + groupSize = config.Length || config.[sIdx + groupSize] <> '#')

                    if canFit then
                        total <- total + recurse (sIdx + groupSize + 1, gIdx + 1)

                total)

    count (0, 0)

let parseLine (line: string) =
    match line.Split ' ' with
    | [| config; groups |] -> config, groups.Split "," |> Array.map int |> List.ofArray
    | _ -> failwith "expected config, groups"

let parseLineExpand (line: string) =
    match line.Split ' ' with
    | [| config; groups |] ->
        List.replicate 5 config |> String.concat "?",
        List.replicate 5 groups
        |> String.concat ","
        |> (fun s -> s.Split ',')
        |> Array.map int
        |> List.ofArray
    | _ -> failwith "expected config, groups"

let solve1 (input: string) : int64 =
    Input.lines input
    |> Array.map parseLine
    |> Array.map (fun (a, b) -> solveRow a b)
    |> Array.sum

let solve2 (input: string) : int64 =
    Input.lines input
    |> Array.map parseLineExpand
    |> Array.map (fun (a, b) -> solveRow a b)
    |> Array.sum
