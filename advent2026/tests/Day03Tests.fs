module Day03Tests

open Advent2026
open Expecto

let day03Tests =


    testList "Day 03" [
        test "Part 1: Solution" {
            let actual = Day03.solve1 (Input.get 2026 3)
            Expect.equal actual 349 ""
        }
        test "Part 2: Solution" {
            let actual = Day03.solve2 (Input.get 2026 3)
            Expect.equal actual 1862 ""
        }
    ]
