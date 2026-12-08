module Day13Tests

open Advent2023
open Expecto

let day13Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day 13" [
        test "Part 1: Example" {
            let actual = Day13.solve1 example
            Expect.equal actual 0 ""
        }
        test "Part 1: Solution" {
            let actual = Day13.solve1 (Input.get 2023 13)
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = Day13.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day13.solve2 (Input.get 2023 13)
            Expect.equal actual 0 ""
        }
    ]
