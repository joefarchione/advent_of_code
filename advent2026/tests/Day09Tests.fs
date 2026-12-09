module Day09Tests

open Advent2026
open Expecto

let day09Tests =

    let example1 =
        [ "...#.."; "......"; "F...F."; "L..7.."; "......"; "...#.." ] |> String.concat "\n"

    let tiny = [ "F-7"; "|#|"; "L-J" ] |> String.concat "\n"

    let example2 =
        [ ".........."
          ".|.F..|..."
          "..|....-.."
          "...L.F-..J"
          "L...#...-."
          ".....-...|"
          "..7#L..|.."
          "|........."
          "..||..-.-."
          ".........." ]
        |> String.concat "\n"

    testList "Day 09" [
        test "Part 1: Example" {
            Expect.equal (Day09.solve1 example1) 290521L ""
        }
        test "Part 1: Tiny" {
            Expect.equal (Day09.solve1 tiny) 50104L ""
        }
        test "Part 1: Larger example" {
            Expect.equal (Day09.solve1 example2) 1853455L ""
        }
        test "Part 1: Solution" {
            let actual = Day09.solve1 (Input.get 2026 9)
            Expect.equal actual 7983854902L ""
        }
        test "Part 2: Example" {
            Expect.equal (Day09.solve2 tiny) 50104L ""
        }
        test "Part 2: Solution" {
            let actual = Day09.solve2 (Input.get 2026 9)
            Expect.equal actual 8670422589L ""
        }
    ]
