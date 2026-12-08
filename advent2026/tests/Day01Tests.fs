module Day01Tests

open Advent2026
open Expecto

let day01Tests =

    let example =
        [
            "57";
            "57";
            "55";
            "57";
            "76";
            "78";
            "57";
            "45";
            "43";
            "78";
            "43";
            "76";
            "43";
            "78";
            "57";
            "45";
            "57";
            "76";
            "43";
            "43";
            "76";
        ]
        |> String.concat "\n"

    testList "Day 01" [
        test "Part 1: Example" {
            let actual = Day01.solve1 example
            Expect.equal actual 186276 ""
        }
        test "Part 1: Solution" {
            let actual = Day01.solve1 (Input.get 2026 1)
            Expect.equal actual 164978112 ""
        }
        test "Part 2: Example" {
            let actual = Day01.solve2 example
            Expect.equal actual 193050 ""
        }
        test "Part 2: Solution" {
            let actual = Day01.solve2 (Input.get 2026 1)
            Expect.equal actual 115458408 ""
        }
    ]
