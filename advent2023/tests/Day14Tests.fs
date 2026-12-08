module Day14Tests

open Advent2023
open Expecto

let day14Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day 14" [
        test "Part 1: Example" {
            let actual = Day14.solve1 example
            Expect.equal actual 0 ""
        }
        test "Part 1: Solution" {
            let actual = Day14.solve1 (Input.get 2023 14)
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = Day14.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day14.solve2 (Input.get 2023 14)
            Expect.equal actual 0 ""
        }
    ]
