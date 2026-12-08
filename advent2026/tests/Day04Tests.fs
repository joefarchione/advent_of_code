module Day04Tests

open Advent2026
open Expecto

let day04Tests =

    testList "Day 04" [
        test "Part 1: Solution" {
            let actual = Day04.solve1 (Input.get 2026 4)
            Expect.equal actual 8144 ""
        }
        test "Part 2: Solution" {
            let actual = Day04.solve2 (Input.get 2026 4)
            Expect.equal actual 1932 ""
        }
    ]
