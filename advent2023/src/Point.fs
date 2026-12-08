namespace Advent2023

type Point = int * int

module Point =
    let west (a, b) = a, b - 1
    let east (a, b) = a, b + 1
    let north (a, b) = a - 1, b
    let south (a, b) = a + 1, b
    let northWest = north >> west
    let northEast = north >> east
    let southWest = south >> west
    let southEast = south >> east

    let surroundingPoints point =
        [ north; northEast; east; southEast; south; southWest; west; northWest ]
        |> List.map (fun f -> f point)

    let distanceL1 (a, b) (x, y) = abs (a - x) + abs (b - y)

    let (-) (a, b) (x, y) = x - a, y - b
    let (+) (a, b) (x, y) = x + a, y + b
