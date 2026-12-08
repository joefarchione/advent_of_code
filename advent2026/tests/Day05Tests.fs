module Day05Tests

open Advent2026
open Expecto

let day05Tests =


    testList "Day 05" [
        test "Part 1: Solution" {
            let actual = Day05.solve1 (Input.get 2026 5)
            Expect.equal actual 25445""
        }
        test "Part 2: Solution" {
            let actual = Day05.solve2 (Input.get 2026 5)
            Expect.equal actual 38265882 ""
        }
    ]
