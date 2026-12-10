namespace Aoc.Common

open System
open System.IO
open System.Net
open System.Net.Http
open HtmlAgilityPack



module AocMap =
    let fromString inp =
        let lines = inp |> AocInput.splitNonEmpty |> Seq.toArray
        let rows = lines.Length
        let cols = lines[0].Length
        Array2D.init cols rows (fun x y -> lines[y][x])

    let print (m: 'T array2d) =
        let cols = Array2D.length1 m
        let rows = Array2D.length2 m
        printfn ""

        for y in 0 .. rows - 1 do
            for x in 0 .. cols - 1 do
                printf "%5s" (string m[x, y])
            printfn ""
        m
