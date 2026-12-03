#load "../Aoc.Common/load.fsx"

open System
open System.IO
open Aoc.Common


let rainbowRoad = [| 'r'; 'o'; 'y'; 'g'; 'b'; 'v' |]
let alwaysStartAt = Seq.head rainbowRoad
let input = Seq.exactlyOne (AocInput.inputLines 2026 2)


let distance x y =
    if x = y then
        Array.length rainbowRoad
    else
        let px = Array.IndexOf(rainbowRoad, x)
        let py = Array.IndexOf(rainbowRoad, y)
        if py > px then py - px else 6 + (py - px)

let pathDistance (path) =
    let initialState = 0, alwaysStartAt
    let next st wp =
        let d, p = st
        let d = d + distance p wp
        (d, wp)

    Seq.fold next initialState path


let part1 = pathDistance input

let part2 input =
    let tallies = input |> Seq.countBy id |> Map.ofSeq

    let rd x y =
        match Map.tryFind y tallies with
        | Some rc -> (distance x y) + (rc - 1) * rainbowRoad.Length
        | None -> 0

    let initalState = rd alwaysStartAt alwaysStartAt, alwaysStartAt
    let remaining = rainbowRoad |> Seq.skip 1 |> Seq.rev

    let walk (d, x) y =
        match rd x y with
        | 0 ->
            //printfn "no stops at %A" y
            (d, x) // no stops at this color
        | add ->
            //printfn "from %A to %A: %A + %A" x y d add
            d + add, y

    remaining |> Seq.fold walk initalState


let example1 = "rybryb"

part2 input
