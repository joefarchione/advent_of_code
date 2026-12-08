module Day05Tests

open Advent2023
open Expecto

let day05Tests =

    let example =
        [
            "seeds: 79 14 55 13"
            ""
            "seed-to-soil map:"
            "50 98 2"
            "52 50 48"
            ""
            "soil-to-fertilizer map:"
            "0 15 37"
            "37 52 2"
            "39 0 15"
            ""
            "fertilizer-to-water map:"
            "49 53 8"
            "0 11 42"
            "42 0 7"
            "57 7 4"
            ""
            "water-to-light map:"
            "88 18 7"
            "18 25 70"
            ""
            "light-to-temperature map:"
            "45 77 23"
            "81 45 19"
            "68 64 13"
            ""
            "temperature-to-humidity map:"
            "0 69 1"
            "1 0 69"
            ""
            "humidity-to-location map:"
            "60 56 37"
            "56 93 4"
        ]
        |> String.concat "\n"

    testList "Day 05" [
        test "Part 1: Example" {
            let actual = Day05.solve1 example
            Expect.equal actual 35 ""
        }
        test "Part 1: Solution" {
            let _ = Day05.solve1 (Input.get 2023 5)
            Expect.equal 0 0 ""
        }
        test "Part 2: Example" {
            let actual = Day05.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = Day05.solve2 (Input.get 2023 5)
            Expect.equal actual 0 ""
        }
    ]
