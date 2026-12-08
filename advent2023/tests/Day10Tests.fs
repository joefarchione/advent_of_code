module Day10Tests

open Advent2023
open Expecto

let day10Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day 10" [
        test "Part 1: Example" {
            let actual = Day10.solve1 example
            Expect.equal actual 0 ""
        }
        test "Part 1: Solution" {
            let actual = Day10.solve1 (Input.get 2023 10)
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = Day10.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day10.solve2 (Input.get 2023 10)
            Expect.equal actual 0 ""
        }
    ]
