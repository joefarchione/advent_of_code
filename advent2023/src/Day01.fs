module Advent2023.Day01

open System

let numbers =
    Map
        [ "zero", 0
          "one", 1
          "two", 2
          "three", 3
          "four", 4
          "five", 5
          "six", 6
          "seven", 7
          "eight", 8
          "nine", 9 ]

let (|Prefix|_|) (p: string) (s: string) =
    if s.StartsWith p then Some(s.Substring p.Length) else None

let calibrationValue (line: string) : int =
    line
    |> Seq.toList
    |> Seq.filter Char.IsAsciiDigit
    |> fun s -> [ Seq.head s; Seq.last s ]
    |> List.toArray
    |> String
    |> int

let calibrationValueWords (line: string) : int =
    let rec aux (line: string) (numbers: char list) : char list =
        match line with
        | Prefix "one" _
        | Prefix "1" _ -> aux line[1..] ('1' :: numbers)
        | Prefix "two" _
        | Prefix "2" _ -> aux line[1..] ('2' :: numbers)
        | Prefix "three" _
        | Prefix "3" _ -> aux line[1..] ('3' :: numbers)
        | Prefix "four" _
        | Prefix "4" _ -> aux line[1..] ('4' :: numbers)
        | Prefix "five" _
        | Prefix "5" _ -> aux line[1..] ('5' :: numbers)
        | Prefix "six" _
        | Prefix "6" _ -> aux line[1..] ('6' :: numbers)
        | Prefix "seven" _
        | Prefix "7" _ -> aux line[1..] ('7' :: numbers)
        | Prefix "eight" _
        | Prefix "8" _ -> aux line[1..] ('8' :: numbers)
        | Prefix "nine" _
        | Prefix "9" _ -> aux line[1..] ('9' :: numbers)
        | l when String.IsNullOrEmpty l -> numbers
        | l -> aux l[1..] numbers in

    aux line []
    |> List.rev
    |> fun numbers -> [ List.head numbers; List.last numbers ]
    |> List.toArray
    |> String
    |> int


let solve1 (input: string) : int =
    Input.lines input |> Array.map calibrationValue |> Array.fold (+) 0

let solve2 (input: string) : int =
    Input.lines input |> Array.map calibrationValueWords |> Array.fold (+) 0
