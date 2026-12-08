module Day07Tests

open Advent2026
open Expecto

let day07Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day 07" [
        test "Part 1: Solution" {
            let actual = Day07.solve1 (Input.get 2026 7)
            Expect.equal actual (16477, 15111) ""
        }
        test "Part 2: Solution" {
            let actual = Day07.solve2 (Input.get 2026 7)
            Expect.equal actual (15797, 15050) ""
        }
    ]
