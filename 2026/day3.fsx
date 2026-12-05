#load "../Aoc.Common/load.fsx"

open System
open Aoc.Common

let input = AocInput.inputFor 2026 3

let exampleOnes = [
    "#...#
    .....
    .....
    .....
    #...#";

    ".#..#
    .....
    .....
    .#..#
    .....";

    ".....
    .....
    .##..
    .##..
    .....";

    "#.###
    .##.#
    ##.##
    .#.#.
    .##.#";
]

let exampleTwos = [
    "#..#
    .##.
    .##.
    #..#"

    "#...#
    .....
    ..#.#
    .....
    #.#.#"

    "#...#..
    .......
    ..#...#
    .......
    #...#..
    .......
    ..#...#"

    ".##..
    .##.#
    .....
    #.##.
    ..##."
]
let exampleFives = [
    "#.#.#
    .....
    #.#.#
    .....
    #.#.#"
]

let exampleThirty = [
    "#####
    #####
    #####
    #####
    #####"
]

let exampleMaps = Map [
    (1, exampleOnes);
    (2, exampleTwos);
    (5, exampleFives);
    (30, exampleThirty)
]

let squareAt m (x1,y1,x2,y2) =
    (Array2D.get m x1 y1 = '#')
    && (Array2D.get m x1 y2 = '#')
    && (Array2D.get m x2 y1 = '#')
    && (Array2D.get m x2 y2 = '#')

let part1 input =
    let m = AocMap.fromString input
    let xl = (Array2D.length2 m) - 1
    let yl = (Array2D.length1 m) - 1
    seq {
        for x1 in 0..(xl) do
            for y1 in 0..(yl) do
                for l in 1..(min (xl - x1) (yl-y1)) do
                    yield (x1,y1,x1+l,y1+l)
    } |> Seq.filter (squareAt m)
    |> Seq.length

//part1 exampleOnes[1]
//part1 input

let part2 input =
    let m = AocMap.fromString input
    let xl = (Array2D.length2 m) - 1
    let yl = (Array2D.length1 m) - 1
    //candidates for the top left corner of the square
    let startingPoints =
        seq {
            for x1 in 0..(xl-1) do
                for y1 in 0..yl do
                    if m.[x1, y1] = '#' then
                        yield (x1, y1)
        }
    // going clockwise find candidates for the second point. it must be at least
    // one right, if it were on the same column or to the left then it wouldn't
    // be the top right.
    let secondPoints (x1,y1) =
        seq {
            for x2 in (x1+1)..xl do
                for y2 in (y1)..yl do
                    if m.[x2, y2] = '#' then
                        yield (x2, y2)
        }

    let validateSquare (x1,y1) (x2,y2) =
        let dx = x2 - x1
        let dy = y2 - y1
        // the 3rd point (lower right) is our vector, rotated right, from the 2nd point
        let x3 = x2 - dy
        let y3 = y2 + dx
        // the 4th point (lower left) is our vector, rotated right, from the 1st point
        let x4 = x1 - dy
        let y4 = y1 + dx
        x3 >= 0 && y3 <= yl && m.[x3, y3] = '#'
        && x4 >= 0 && y4 <= yl && m.[x4, y4] = '#'

    seq {
        for p1 in startingPoints do
            for p2 in secondPoints p1 do
                if validateSquare p1 p2 then
                    yield (p1, p2)
    } |> Seq.length
