module Day02Tests

open Advent2026
open Expecto

let day02Tests =

    testList "Day 02" [
        test "Part 1: Solution" {
            let actual = Day02.solve1 (Input.get 2026 2)
            Expect.equal actual 3315 ""
        }
        test "Part 2: Solution" {
            let actual = Day02.solve2 (Input.get 2026 2)
            Expect.equal actual 5407 ""
        }
    ]
