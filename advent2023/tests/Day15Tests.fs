module Day15Tests

open Advent2023
open Expecto

let day15Tests =

    let example =
        [ "rn=1,cm-,qp=3,cm=2,qp-,pc=4,ot=9,ab=5,pc-,pc=6,ot=7" ] |> String.concat "\n"

    testList "Day 15" [
        test "Part 1: Example" {
            let actual = Day15.solve1 example
            Expect.equal actual 1320 ""
        }
        test "Part 1: Solution" {
            let actual = Day15.solve1 (Input.get 2023 15)
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = Day15.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day15.solve2 (Input.get 2023 15)
            Expect.equal actual 0 ""
        }
    ]
