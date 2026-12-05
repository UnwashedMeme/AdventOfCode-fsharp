#load "../Aoc.Common/load.fsx"

open System
open Aoc.Common

let input = AocInput.inputFor 2026 4 |> AocInput.splitNonEmpty |> Seq.toArray

let example = AocInput.exampleFor 2026 4 |> Seq.toArray

let colorCount barcode =
    barcode |> Seq.except ['?'] |> Seq.countBy id |> Seq.length



let matchTest (inst:array<char>) (bc:string) =
    let rec loop (inst:array<char>) i =
        if i >= bc.Length then
            Some inst
        else
            let ii = i % inst.Length
            match (inst[ii], bc[i]) with
                    | (_, '?') ->  loop inst (i+1)
                    | ('?', v) -> loop (Array.updateAt ii v inst ) (i+1)
                    | (u, v) when u = v-> loop inst (i+1)
                    | _ -> None
    loop inst 0

let blank i =
    Array.create i '?'

let instructionsFor (barcode:string) =
    let colorCount = colorCount barcode
    let rec search i =
        if i > barcode.Length then
            failwith "wtf"
        else
            let inst = blank i
            match matchTest inst barcode with
            | Some inst -> printfn "instructions: %A" (String inst); i
            | None -> search (i+1)
    search (max 1 colorCount)

let part1 input =
    input
    |> Array.map instructionsFor
    |> Array.sum


let example2 = AocInput.splitNonEmpty "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r"

let part2 (input: seq<string>) =
    let combined = System.String.Concat input
    instructionsFor combined
