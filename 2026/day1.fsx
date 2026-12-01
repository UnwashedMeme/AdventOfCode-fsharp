#load "../Aoc.Common/load.fsx"
//#r "../Aoc.Common/bin/Release/net10.0/Aoc.Common.dll"
open System
open System.IO
open Aoc.Common

let sortedNumbers input =
    let numbers = input |> Input.parseInts
    let initialMap = Map.empty
    numbers
        |> Seq.countBy id
        |> Seq.sortByDescending (fun (a,b)-> b)
        |> Seq.map (fun (a,b)->a)

let part1 input =
    sortedNumbers input
        |> Seq.take 3
        |> Seq.fold (fun x y -> x * y) 1

let part2 input =
    sortedNumbers input
        |> Seq.rev
        |> Seq.take 3
        |> Seq.fold (fun x y -> x * y) 1


let input = (Input.inputFor 2026 1)
part1 input
part2 input
