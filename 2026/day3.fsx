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

let squaresFor (x1,y1) l =
    seq {
        yield (x1,y1,x1,y1)
    }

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
part1 input
