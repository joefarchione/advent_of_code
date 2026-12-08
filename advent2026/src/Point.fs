namespace Advent2026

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

    let add (a, b) (x, y) = a + x, b + y
    let sub (a, b) (x, y) = a - x, b - y          // p - q: the step from q to p

    // Tuple operators, named so they don't shadow integer + and -
    let (.+) p q = add p q
    let (.-) p q = sub p q

    let rotateCW (dr, dc) = dc, -dr              // east (0,1) -> south (1,0)
    let rotateCCW (dr, dc) = -dc, dr             // east (0,1) -> north (-1,0)
    let midPoint (a,b) (x,y) = (a + x) / 2, (b + y) / 2
