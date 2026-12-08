module Day12Tests

open Advent2023
open Expecto

let day12Tests =

    let example =
        [
            "???.### 1,1,3"
            ".??..??...?##. 1,1,3"
            "?#?#?#?#?#?#?#? 1,3,1,6"
            "????.#...#... 4,1,1"
            "????.######..#####. 1,6,5"
            "?###???????? 3,2,1"
        ]
        |> String.concat "\n"

    testList "Day 12" [
        test "Part 1: Example" {
            let actual = Day12.solve1 example
            Expect.equal actual 21 ""
        }
        test "Part 1: Solution" {
            let actual = Day12.solve1 (Input.get 2023 12)
            Expect.equal actual 7857 ""
        }
        test "Part 2: Example" {
            let actual = Day12.solve2 example
            Expect.equal actual 525152 ""
        }
        test "Part 2: Solution" {
            let actual = Day12.solve2 (Input.get 2023 12)
            Expect.equal actual 28606137449920L ""
        }
    ]
