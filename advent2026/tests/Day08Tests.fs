module Day08Tests

open Advent2026
open Expecto

let day08Tests =

    let example =
        [
            "Seed: abcde"
            "Password start: 60"
            "Password length: 8"
        ]
        |> String.concat "\n"

    testList "Day 08" [
        test "Part 1: Example" {
            let actual = Day08.solve1 example
            Expect.equal actual "dceacbed" ""
        }
        test "Part 1: Solution" {
            let actual = Day08.solve1 (Input.get 2026 8)
            Expect.equal actual "gngnvpfmrjnvgjpf" ""
        }
        test "Part 2: Solution" {
            let actual = Day08.solve2 (Input.get 2026 8)
            Expect.equal actual "vmfpmrjnvpfgmrjn" ""
        }
    ]
