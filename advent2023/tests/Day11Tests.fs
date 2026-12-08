module Day11Tests

open Advent2023
open Expecto

let day11Tests =

    let example =
        [
            "...#......"
            ".......#.."
            "#........."
            ".........."
            "......#..."
            ".#........"
            ".........#"
            ".........."
            ".......#.."
            "#...#....."
        ]
        |> String.concat "\n"

    testList "Day 11" [
        test "Part 1: Example" {
            let actual = Day11.solve1 example
            Expect.equal actual 374 ""
        }
        test "Part 1: Solution" {
            let actual = Day11.solve1 (Input.get 2023 11)
            Expect.equal actual 9724940 ""
        }
        test "Part 2: Solution" {
            let actual = Day11.solve2 (Input.get 2023 11)
            Expect.equal actual 569052586852L ""
        }
    ]
