open Expecto

[<EntryPoint>]
let main args =
    let allTests =
        testList "All Days" [
            Day11Tests.day11Tests
            Day12Tests.day12Tests
            Day13Tests.day13Tests
            Day09Tests.day09Tests
            Day05Tests.day05Tests
            Day10Tests.day10Tests
            Day25Tests.day25Tests
            Day14Tests.day14Tests
            Day15Tests.day15Tests
            Day18Tests.day18Tests
            Day19Tests.day19Tests
            Day22Tests.day22Tests
        ]
    runTestsWithCLIArgs [] args allTests
