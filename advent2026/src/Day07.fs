module Advent2026.Day07

open MathNet.Numerics.LinearAlgebra
open Advent2026.Utils.Text


type Equation = (string * float) list * Point

module Equation =

    let parse (line: string) : Equation =
        match line with
        | Re @"(\w+) is ([+-]?\d+),\s*([+-]?\d+) from (\w+)" [ name; a; b; target ] ->
            [ name, 1.0; target, -1.0 ], (int a, int b)
        | Re @"(\w+) is between (\w+) and (\w+)" [ name; a; b ] -> [ name, 2.0; a, -1.0; b, -1.0 ], (0, 0)
        | Re @"(\w+) is at ([+-]?\d+),\s*([+-]?\d+)" [ name; a; b ] -> [ name, 1.0 ], (int a, int b)
        | _ -> failwithf "Invalid instruction: %s" line


let solveSystem (equations: Equation[]) : Map<string, Point> =
    let names =
        equations
        |> Array.collect (fst >> List.map fst >> Array.ofList)
        |> Array.distinct

    let index = names |> Array.mapi (fun i n -> n, i) |> Map.ofArray

    let A = DenseMatrix.zero<float> equations.Length names.Length
    let B = DenseMatrix.zero<float> equations.Length 2

    equations
    |> Array.iteri (fun row (terms, (x, y)) ->
        for name, c in terms do
            A[row, index[name]] <- A[row, index[name]] + c

        B[row, 0] <- float x
        B[row, 1] <- float y)

    let svd = A.Svd(computeVectors = true)
    let solution = svd.Solve B
    let nullSpace = svd.VT.SubMatrix(svd.Rank, names.Length - svd.Rank, 0, names.Length)
    let eps = 1e-9

    names
    |> Array.mapi (fun i name -> i, name)
    |> Array.filter (fun (i, _) -> nullSpace.Column(i).AbsoluteMaximum() < eps)
    |> Array.map (fun (i, name) -> name, (int (round solution[i, 0]), int (round solution[i, 1])))
    |> Map.ofArray

let locate (name: string) (input: string) : int * int =
    let positions = input |> Input.lines |> Array.map Equation.parse |> solveSystem

    match Map.tryFind name positions with
    | Some p -> p
    | None -> failwithf "%s cannot be determined" name

let solve1 (input: string) : int * int = locate "SHOVEL" input

let solve2 (input: string) : int * int = locate "X" input
