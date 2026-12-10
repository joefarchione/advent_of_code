open Expecto

[<EntryPoint>]
let main args =
    let allTests =
        testList "All Days" [
            Day01Tests.day01Tests
            Day02Tests.day02Tests
            Day03Tests.day03Tests
            Day04Tests.day04Tests
            Day05Tests.day05Tests
            Day06Tests.day06Tests
            Day07Tests.day07Tests
            Day08Tests.day08Tests
            Day09Tests.day09Tests
            Day10Tests.day10Tests
        ]
    runTestsWithCLIArgs [] args allTests
