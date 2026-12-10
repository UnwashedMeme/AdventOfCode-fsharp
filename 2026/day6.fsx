#load "./Aoc.Common/load.fsx"

open System
open Aoc.Common

let input = AocInput.inputFor 2026 6

let example =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

let parseline (l: string) =
    let parts = l.Split('-')
    let id = parts.[0] |> int
    let connections = parts.[1].Split(',') |> Seq.map int
    id, connections

let addConnection (m: Map<int, Set<int>>) (x, y) =
    let xl = Map.tryFind x m |> Option.defaultValue Set.empty |> Set.add y
    let yl = Map.tryFind y m |> Option.defaultValue Set.empty |> Set.add x
    m |> Map.add x xl |> Map.add y yl

let recordConnections (conns: seq<int * seq<int>>) =
    let expand (id, links) =
        links |> Seq.fold (fun ls l -> (id, l) :: ls) []
    conns |> Seq.collect expand |> Seq.fold addConnection Map.empty

let isCorner (id: int) (links: Set<int>) = links.Count = 2

let isEdge (id: int) (links: Set<int>) = links.Count = 3

let buildGrid (conns: Map<int, Set<int>>) =
    let minid = conns.Keys |> Seq.min
    let maxid = conns.Keys |> Seq.max
    let count = conns.Count
    let gridsize = int (Math.Sqrt(float count))
    printfn "count: %d min-max: %d-%d" count minid maxid
    printfn "gridsize: %d" gridsize
    let grid = Array2D.create gridsize gridsize 0
    let mutable remaining = conns
    let placeAt (x, y) id =
        if remaining.ContainsKey id then
            grid.[x, y] <- id
            remaining <- remaining.Remove id
        else
            failwith "already placed"
    let tryPlaceAt (x, y) id =
        match id with
        | None -> None
        | Some id ->
            placeAt (x, y) id
            Some id
    let neighbors (x, y) =
        seq {
            if x > 0 then
                yield grid.[x - 1, y]
            if x < gridsize - 1 then
                yield grid.[x + 1, y]
            if y > 0 then
                yield grid.[x, y - 1]
            if y < gridsize - 1 then
                yield grid.[x, y + 1]
        }

    let connectedTo (others: seq<int>) (candidates: Map<int, _>) =
        let others = Seq.except [ 0 ] others
        if Seq.isEmpty others then
            candidates.Keys |> Seq.map int
        else
            Set.intersectMany (others |> Seq.map (fun o -> conns.[o]))
            |> Seq.filter (fun x -> candidates.ContainsKey x)

    let placeIfOneFor (x, y) candidates =
        if grid.[x, y] <> 0 then
            None
        else
            let ns = List.ofSeq (neighbors (x, y))
            match List.length ns with
            | 0 -> failwith "off grid"
            | 1 -> failwith "off grid"
            | 2 -> Map.filter isCorner candidates
            | 3 -> Map.filter isEdge candidates
            | _ -> candidates
            |> connectedTo ns
            |> Seq.tryExactlyOne
            |> tryPlaceAt (x, y)
    printfn "initial %d" remaining.Count
    // Place a corner in the top left
    let topLeft = remaining |> Map.filter isCorner |> Map.keys |> Seq.head
    topLeft |> placeAt (0, 0)
    // place the next two around it, there will be two matches but the rotation doesn't matter so just go
    remaining |> connectedTo [ topLeft ] |> Seq.head |> placeAt (1, 0)
    remaining |> connectedTo [ topLeft ] |> Seq.head |> placeAt (0, 1)
    while remaining.Count > 0 do
        for i = 0 to gridsize - 1 do
            for j = 0 to gridsize - 1 do
                remaining |> placeIfOneFor (i, j) |> ignore

        printfn "remaining %d" remaining.Count
    grid

let econns = example |> AocInput.splitNonEmpty |> Seq.map parseline |> recordConnections
let eg = buildGrid econns
AocMap.print eg |> ignore



let conns =
    input |> AocInput.splitNonEmpty |> Seq.map parseline |> recordConnections

let g = buildGrid conns

let part1 =
    let gridsize = Array2D.length1 g
    let mid = gridsize / 2
    printfn "left: %A right: %A" (mid) ((gridsize - 1) - mid)
    g.[mid, mid]

let part2 =
    //The light with ID 1 goes at coordinates 47,30.
    //The light with ID 2 goes at coordinates 29,59.
    //The light with ID 3 goes at coordinates 56,35.
    let checkOrientation g =
        let x1,y1 = AocMap.find g 1 |> Option.get
        let d1 = (47-x1, 30-y1)
        let x2,y2 = AocMap.find g 2 |> Option.get
        let d2 = (29-x2, 59-y2)
        let x3,y3 = AocMap.find g 3 |> Option.get
        let d3 = (56-x3, 35-y3)
        if d1 <> d2 || d1 <> d3 then
            None
        else
            let tx,ty = AocMap.find g 2026 |> Option.get
            Some (tx + fst d1, ty + snd d1)
    seq {
        yield g
        let mutable g = g
        for i = 0 to 2 do
            yield AocMap.rotateClockwise g
            g <- AocMap.rotateClockwise g
        yield AocMap.rotateClockwise g
    } |> Seq.choose checkOrientation |> Seq.head
