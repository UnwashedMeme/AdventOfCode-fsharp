namespace Aoc.Common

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

    let rotateClockwise (m: 'T array2d) =
        let cols = Array2D.length1 m
        let rows = Array2D.length2 m
        Array2D.init rows cols (fun x y -> m[y, cols - x - 1])

    let find (m: 'T array2d) (value: 'T) =
        let cols = Array2D.length1 m
        let rows = Array2D.length2 m
        seq {
            for y in 0 .. rows - 1 do
                for x in 0 .. cols - 1 do
                    if m[x, y] = value then
                        yield (x, y)
        } |> Seq.tryHead
