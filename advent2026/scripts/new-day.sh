#!/usr/bin/env bash
# Scaffold a new Advent of Code day: source file, test file, and project wiring.
# Usage: scripts/new-day.sh <day-number>
set -euo pipefail

if [[ $# -ne 1 ]]; then
    echo "usage: $0 <day-number>" >&2
    exit 1
fi

if ! [[ "$1" =~ ^[0-9]+$ ]] || (( 10#$1 < 1 || 10#$1 > 25 )); then
    echo "error: day must be an integer between 1 and 25" >&2
    exit 1
fi

D=$((10#$1))                          # unpadded:  5 or 13
DD=$(printf '%02d' "$D")              # 2-digit:   05 or 13
DAY="Day${DD}"                        # PascalCase: Day05 or Day13
DAYC="day${DD}"                       # camelCase:  day05 or day13

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

SRC_FILE="src/${DAY}.fs"
TEST_FILE="tests/${DAY}Tests.fs"
SRC_FSPROJ="src/advent2026.fsproj"
TEST_FSPROJ="tests/Tests.fsproj"
SRC_PROGRAM="src/Program.fs"
TEST_PROGRAM="tests/Program.fs"

for f in "$SRC_FILE" "$TEST_FILE"; do
    if [[ -e "$f" ]]; then
        echo "error: $f already exists" >&2
        exit 1
    fi
done

cat > "$SRC_FILE" <<EOF
module Advent2026.${DAY}


let solve1 (input: string) : int =
    let _ = Input.lines input
    0

let solve2 (input: string) : int =
    let _ = Input.lines input
    0
EOF

cat > "$TEST_FILE" <<EOF
module ${DAY}Tests

open Advent2026
open Expecto

let ${DAYC}Tests =

    let example =
        [
        ]
        |> String.concat "\n"

    testList "Day ${DD}" [
        test "Part 1: Example" {
            let actual = ${DAY}.solve1 example
            Expect.equal actual 0 ""
        }
        test "Part 1: Solution" {
            let actual = ${DAY}.solve1 (Input.get 2026 ${D})
            Expect.equal actual 0 ""
        }
        test "Part 2: Example" {
            let actual = ${DAY}.solve2 example
            Expect.equal actual 0 ""
        }
        test "Part 2: Solution" {
            let actual = ${DAY}.solve2 (Input.get 2026 ${D})
            Expect.equal actual 0 ""
        }
    ]
EOF

# Insert <Compile Include="DayXX.fs" /> before Program.fs in src project
sed -i "/<Compile Include=\"Program.fs\" \/>/i\\    <Compile Include=\"${DAY}.fs\" />" "$SRC_FSPROJ"

# Insert <Compile Include="DayXXTests.fs" /> before Program.fs in test project
sed -i "/<Compile Include=\"Program.fs\" \/>/i\\    <Compile Include=\"${DAY}Tests.fs\" />" "$TEST_FSPROJ"

# Insert `solve N DayXX.solve1 DayXX.solve2` before the trailing `0` in src/Program.fs
# (\r* tolerates CRLF line endings)
sed -i "/^    0\r*$/i\\    solve ${D} ${DAY}.solve1 ${DAY}.solve2" "$SRC_PROGRAM"

# Insert `DayXXTests.dayXXTests` before the closing `]` of the test list
sed -i "/^        \]\r*$/i\\            ${DAY}Tests.${DAYC}Tests" "$TEST_PROGRAM"

cat <<EOF
scaffolded $DAY:
  $SRC_FILE
  $TEST_FILE
wired into:
  $SRC_FSPROJ
  $TEST_FSPROJ
  $SRC_PROGRAM
  $TEST_PROGRAM

run all tests:        make test
run only this day:    make test DAY=$D
run main solver:      dotnet run --project src
EOF
