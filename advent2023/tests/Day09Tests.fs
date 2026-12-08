module Day09Tests

open Advent2023
open Expecto

let day09Tests =

    let example =
        [ "0 3 6 9 12 15"; "1 3 6 10 15 21"; "10 13 16 21 30 45" ] |> String.concat "\n"

    testList "Day 09" [
        test "Part 1: Example" {
            let actual = Day09.solve1 example
            Expect.equal actual 114 ""
        }
        test "Part 1: Solution" {
            let actual = Day09.solve1 (Input.get 2023 9)
            Expect.equal actual 1789635132 ""
        }
        test "Part 2: Example" {
            let actual = Day09.solve2 example
            Expect.equal actual 2 ""
        }
        test "Part 2: Solution" {
            let actual = Day09.solve2 (Input.get 2023 9)
            Expect.equal actual 0 ""
        }
    ]
