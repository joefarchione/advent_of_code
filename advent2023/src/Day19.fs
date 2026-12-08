module Advent2023.Day19

open System
open System.Text.RegularExpressions

type Part = { x: int; m: int; a: int; s: int }

module Part =
    let getCategory part (c: string) =
        match c with
        | "a" -> part.a
        | "s" -> part.s
        | "m" -> part.m
        | "x" -> part.x
        | _ -> failwith "not defined"

    let OfString (s: string) =
        let m = Utils.Text.reMatch s @"\{x=(\d+),m=(\d+),a=(\d+),s=(\d+)\}"

        {
            x = int m.Groups.[1].Value
            m = int m.Groups.[2].Value
            a = int m.Groups.[3].Value
            s = int m.Groups.[4].Value
        }

    let score part = part.a + part.m + part.s + part.x

type Workflow = { name: string; conditions: (string * string * int * string) list; defaultTarget: string }


module Workflow =
    let OfString (s: string) : Workflow =
        let name: string = s.Split '{' |> Array.head

        let conditions =
            let m = Utils.Text.reMatches s @"(\w)([\>\<])(\d+):(\w+)"

            [
                for x in m -> x.Groups.[1].Value, x.Groups.[2].Value, int x.Groups.[3].Value, x.Groups[4].Value
            ]

        let defaultTarget = Utils.Text.reMatch s @"[,{](\w+)\}$" |> _.Groups.[1].Value

        { name = name; conditions = conditions; defaultTarget = defaultTarget }


let parse (input: string) =
    let lines = Input.lines input |> List.ofArray
    let a, b = Utils.List.split "" lines |> Option.get

    let workflows =
        List.map Workflow.OfString a |> List.map (fun w -> w.name, w) |> Map.ofList

    let parts = List.map Part.OfString b
    workflows, parts


let evalCondition category operator value target part =
    let catValue = Part.getCategory part category

    match operator with
    | "<" -> catValue < value
    | ">" -> catValue > value
    | _ -> false

let evalWorkflow (workflow: Workflow) part =
    let rec aux conditions =
        match conditions with
        | (category, operator, value, target) :: rest ->
            if evalCondition category operator value target part then
                target
            else
                aux rest
        | [] -> workflow.defaultTarget

    aux workflow.conditions

let evalPart workflows part =
    let rec aux target =
        let wf = Map.find target workflows
        let target = evalWorkflow wf part

        if target = "A" then true
        elif target = "R" then false
        else aux target in

    aux "in"

let solve1 (input: string) : int =
    let workflows, parts = parse input
    List.filter (evalPart workflows) parts |> List.map Part.score |> List.sum


type Ranges = { x: int * int; m: int * int; a: int * int; s: int * int }

module Ranges =
    let get ranges (c: string) =
        match c with
        | "x" -> ranges.x
        | "m" -> ranges.m
        | "a" -> ranges.a
        | "s" -> ranges.s
        | _ -> failwith "not defined"

    let set (ranges: Ranges) (c: string) r =
        match c with
        | "x" -> { ranges with x = r }
        | "m" -> { ranges with m = r }
        | "a" -> { ranges with a = r }
        | "s" -> { ranges with s = r }
        | _ -> failwith "not defined"

    let size (lo, hi) = if hi < lo then 0L else int64 (hi - lo + 1)

    let combinations r = size r.x * size r.m * size r.a * size r.s


let splitRange (cat: string) (op: string) (value: int) ranges =
    let lo, hi = Ranges.get ranges cat

    match op with
    | "<" -> Ranges.set ranges cat (lo, min hi (value - 1)), Ranges.set ranges cat (max lo value, hi)
    | ">" -> Ranges.set ranges cat (max lo (value + 1), hi), Ranges.set ranges cat (lo, min hi value)
    | _ -> failwith "not defined"


let countAccepted (workflows: Map<string, Workflow>) =
    let rec aux target ranges =
        if Ranges.combinations ranges = 0L then 0L
        elif target = "A" then Ranges.combinations ranges
        elif target = "R" then 0L
        else
            let wf = Map.find target workflows

            let rec walk conditions ranges =
                match conditions with
                | (cat, op, value, t) :: rest ->
                    let passR, failR = splitRange cat op value ranges
                    aux t passR + walk rest failR
                | [] -> aux wf.defaultTarget ranges

            walk wf.conditions ranges

    let initial: Ranges = { x = (1, 4000); m = (1, 4000); a = (1, 4000); s = (1, 4000) }
    aux "in" initial


let solve2 (input: string) : int64 =
    let workflows, _ = parse input
    countAccepted workflows
