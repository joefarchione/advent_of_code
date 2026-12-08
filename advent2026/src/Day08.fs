module Advent2026.Day08
open Advent2026.Utils.Text


let parse (input: string) =
    match input with
    | Re @"Seed:\s*(\w+)\s+Password start:\s*(\d+)\s+Password length:\s*(\d+)" [ seed; start; length;] ->
        seed, int start, int length, int start + int length
    | _ -> failwithf "Invalid input: %s" input

let reverse (s: string) = s.ToCharArray() |> Array.rev |> System.String

let algorithm (seed,  start, length,  needed) = 
    let rec aux (password:string) (i:int) = 
        if password.Length >= needed then password
        else aux (password + reverse password.[i..i+i]) (i + 1)
    in
    (aux seed 0).[start - 1 .. start + length - 2]

let solve1 (input: string) : string =
    input |> parse |> algorithm

/// Letter at 0-based position `p` of the extended seed, without building it.
/// Step k appends, reversed, the k letters at positions k-1 .. 2k-2; its block starts
/// at seed.Length + k(k-1)/2. So a position past the seed maps back to an earlier one.
let rec charAt (seed: string) (p: int64) : char =
    let l0 = int64 seed.Length

    if p < l0 then
        seed[int p]
    else
        let m = p - l0
        let blockStart k = k * (k - 1L) / 2L
        // Largest k with blockStart k <= m: estimate with sqrt, then correct rounding
        let rec fix k =
            if blockStart k > m then fix (k - 1L)
            elif blockStart (k + 1L) <= m then fix (k + 1L)
            else k

        let k = fix (int64 ((1.0 + sqrt (1.0 + 8.0 * float m)) / 2.0))
        charAt seed (2L * k - 2L - (m - blockStart k))

let solve2 (input: string) : string =
    let seed, start, length, _ = parse input
    // "Password start" counts letters from 1
    let first = 100_000_000_000_000L + int64 start - 1L
    Array.init length (fun i -> charAt seed (first + int64 i)) |> System.String
