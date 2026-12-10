module Day10Tests

open Advent2026
open Expecto

let day10Tests =

    let example =
        [
            "###################"
            "#@#...#@....#@....#"
            "#.#.#.#.###.#.#####"
            "#...#.#.#.#.#.#...#"
            "#.#####.#.#.#.#.#.#"
            "#....S#...#S#...#S#"
            "###################"
            ""
            "#########################"
            "#@..#.#@....#@..#.#@....#"
            "#.###.#.#####.#.#.#####.#"
            "#.....#.#...#.#.#.#.#...#"
            "#####.#.#.###.###.#.#.###"
            "#....S#....S#....S#....S#"
            "#########################"
            ""
            "#########################"
            "#@..#...#@....#.#@......#"
            "#.#.#.#.#.#####.#.#.#####"
            "#.#...#.#.#.....#.#.....#"
            "#.#######.#.###.#.#####.#"
            "#...#...#.#...#.#.#...#.#"
            "#.#.#.###.###.#.#.###.#.#"
            "#.#....S#.....#S#...#..S#"
            "#########################"
        ]
        |> String.concat "\n"

    testList "Day 10" [
        test "Part 1: Example" {
            let actual = Day10.solve1 example
            Expect.equal actual 48384L ""
        }
        test "Part 1: Regions" {
            let actual = Day10.parse example |> Array.map Day10.minInstructions
            Expect.equal actual [| 28L; 36L; 48L |] ""
        }
        test "Part 1: Solution" {
            let actual = Day10.solve1 (Input.get 2026 10)
            Expect.equal actual 39267072000L ""
        }
        test "Part 2: Example" {
            let actual = Day10.solve2 example
            Expect.equal actual 11424L ""
        }
        test "Part 2: Regions" {
            let actual = Day10.parse example |> Array.map Day10.minBroadcasts
            Expect.equal actual [| 21L; 16L; 34L |] ""
        }
        test "Part 2: Solution" {
            let actual = Day10.solve2 (Input.get 2026 10)
            Expect.equal actual 902562360L ""
        }
    ]
