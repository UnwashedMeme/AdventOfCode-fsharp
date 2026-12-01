open System
open System.IO

let baseDir = __SOURCE_DIRECTORY__

let exampleFilename = Path.Combine(baseDir, "data/day1-example.txt")
let inputFilename = Path.Combine(baseDir, "data/day1-input.txt")

let readFile fn = fn |> File.ReadLines |> Seq.filter (fun l -> l.Length > 0)

let parseNumbers (input: string seq) =
    input |> Seq.map int

let sortedNumbers inputFilename =
    let numbers = readFile inputFilename |> parseNumbers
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

let part1 inputFilename =
    sortedNumbers inputFilename
        |> Seq.take 3
        |> Seq.fold (fun x y -> x * y) 1

let part2 inputFilename =
    sortedNumbers inputFilename
        |> Seq.rev
        |> Seq.take 3
        |> Seq.fold (fun x y -> x * y) 1



let example =
    part2 exampleFilename

part2 inputFilename
