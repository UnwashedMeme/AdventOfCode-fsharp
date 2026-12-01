open System
open System.IO
open System.Collections.Generic
open System.Text.RegularExpressions


let baseDir = __SOURCE_DIRECTORY__

let exampleFilename = Path.Combine(baseDir, "data/day12-example.txt")
let inputFilename = Path.Combine(baseDir, "data/day12-input.txt")

let readFile fn = fn |> File.ReadLines

type ParseState =
    | Blank
    | Index
    | ShapeLine
    | Region

type gift = 
    { index: int
      shape: char array2d
      opts: array<char array2d>  }

type region =
    { rows: int
      columns: int
      shapes: int array }
    
let printSpace (sp: char array2d) = 
    for r in 0 .. Array2D.length1 sp - 1 do
        let row = sp[r, *]
        printfn "%s" (new System.String(row))


let rotate90 shape =
    let rows = Array2D.length1 shape
    let cols = Array2D.length2 shape
    Array2D.init cols rows (fun r c -> shape[rows - 1 - c, r])

let flipHorizontal shape =
    let rows = Array2D.length1 shape
    let cols = Array2D.length2 shape
    Array2D.init rows cols (fun r c -> shape[r, cols - 1 - c])

let allforms shape = 
    seq {
        yield shape
        for i in 0..2 do
            let shape = rotate90 shape
            yield shape
        let shape = flipHorizontal shape
        yield shape
        for i in 0..2 do
            let shape = rotate90 shape
            yield shape
    } |> Set.ofSeq |> Set.toArray




let parse (lines: string seq) =
    let initialState = Blank, List.empty, List.empty

    let parseRegion (line:string) =
        let parts = line.Split ": "
        let dim = parts[0]
        let dims = dim.Split 'x' |> Array.map int
        let counts = parts[1].Split ' ' |> Array.map int
        {rows=dims[1]; columns=dims[0]; shapes=counts }
        

    let extract state (line: string) =
        let ps, gifts, regions = state

        match ps with
        | Blank when Regex.IsMatch(line, "^[0-9]:") ->
            let newShape = Array.empty
            (ShapeLine, newShape :: gifts, regions)
        | ShapeLine when line = "" -> (Blank, gifts, regions)
        | ShapeLine ->
            let shape :: gifts = gifts
            let shape = Array.append shape [| line |]
            (ShapeLine, shape :: gifts, regions)
        | Blank when Regex.IsMatch(line, "^[0-9]+x[0-9]+: ") -> 
            (Blank, gifts, (parseRegion line) :: regions)

    let _, gifts, regions = lines |> Seq.fold extract initialState
    let gifts = 
        gifts |> Array.ofSeq 
        |> Array.mapi (fun i g -> 
            let shape = array2D g
            {index=i; shape=shape; opts=allforms shape})
    
    gifts, regions

let gifts, regions = inputFilename |> readFile |> parse
// printfn "gifts: %A" gifts
//printfn "regions: %A" regions


let naiveDFS shapes region =
    let space = Array2D.create region.rows region.columns '.'
        

//let region = Seq.head regions
//printfn "%A" region
//naiveDFS gifts (Seq.head regions) |> printSpace

