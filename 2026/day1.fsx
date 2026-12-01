#load "../Aoc.Common/load.fsx"
//#r "../Aoc.Common/bin/Release/net10.0/Aoc.Common.dll"
open System
open System.IO
open Aoc.Common

let sortedNumbers input =
    let numbers = input |> Input.parseInts
    let initialMap = Map.empty
    let increment = function
        | None -> Some 1
        | Some v -> Some (v + 1)
    let indexer (m: Map<int,int>) i =
        Map.change i increment m
    numbers
        |> Seq.fold indexer initialMap
        |> Map.toSeq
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
