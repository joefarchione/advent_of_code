module Day06Tests

open Advent2026
open Expecto

let day06Tests =

    testList "Day 06" [
        test "Part 1: Solution" {
            let actual = Day06.solve1 (Input.get 2026 6)
            Expect.equal actual 1487 ""
        }
        test "Part 2: Solution" {
            let actual = Day06.solve2 (Input.get 2026 6)
            Expect.equal actual (42, 55) ""
        }
    ]
