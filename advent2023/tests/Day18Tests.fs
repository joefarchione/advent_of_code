module Day18Tests

open Advent2023
open Expecto

let day18Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day 18" [
        test "Part 1: Example" {
            let actual = Day18.solve1 example
            Expect.equal actual 0 ""
        }
        test "Part 1: Solution" {
            let actual = Day18.solve1 (Input.get 2023 18)
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = Day18.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day18.solve2 (Input.get 2023 18)
            Expect.equal actual 0 ""
        }
    ]
