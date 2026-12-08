module Advent2023.Day08

open System.Text.RegularExpressions

let wrap arr =
    let len = Array.length arr

    if len = 0 then
        failwith "array is empty, can't wrap"

    Seq.initInfinite (fun i -> arr.[i % len])

let parseNodes (line: string) =
    let m = Regex.Matches(line, @"\w+") in

    if m.Count > 1 then
        m.[0].Value, (m.[1].Value, m.[2].Value)
    else
        failwith "must have 3 nodes"

let parseInput (input: string array) =
    let instructions = input.[0].ToCharArray() |> wrap
    let network = input.[2..] |> Array.map parseNodes |> Map.ofArray
    instructions, network

let countSteps
    (startNode: string)
    (instructions: seq<(string * string) -> string>)
    (network: Map<string, string * string>)
    =
    instructions
    |> Seq.scan (fun node move -> move (Map.find node network)) startNode
    |> Seq.findIndex (fun node -> node.EndsWith "Z")
    |> int64

let solve1 (input: string) : int =
    let instructions, network = input |> Input.lines |> parseInput

    instructions
    |> Seq.map (fun c -> if c = 'R' then snd else fst)
    |> Seq.scan (fun node instruction -> Map.find node network |> instruction) "AAA"
    |> Seq.findIndex (fun node -> node = "ZZZ")

let solve2 (input: string) : int64 =
    let instructions, network = input |> Input.lines |> parseInput

    // Use a shared sequence of move functions
    let moves = instructions |> Seq.map (fun c -> if c = 'R' then snd else fst)

    network.Keys
    |> Seq.filter (fun s -> s.EndsWith "A")
    |> Seq.map (fun start -> countSteps start moves network)
    |> Seq.fold Utils.lcm 1L
