#load "../Aoc.Common/load.fsx"

open System
open Aoc.Common

let input = AocInput.inputFor 2026 5


// [A]: When pressed, appends A to the displayed value. (If the displayed value
// was 0, it is replaced with A instead.) So, if the screen currently shows 0,
// pushing [3] once would change the value to 3, and pushing it a second time
// would change the value to 33.
let appendA (a:string) (screen:string) =
    if screen = "0" then
        a
    else
        $"{screen}{a}"

// [*A]: When pressed, multiplies the displayed value by A. If the screen currently shows 0, pushing [*11] once would leave the value as 0; if the screen currently shows 123, pushing [*11] would change the value to 1353.
let multA (a:string) (screen:string) =
    let si = int screen
    let sa = int a
    let v = si * sa
    $"{v}"

// [/A]: When pressed, divides the displayed value by A, rounded down. If the
// screen currently shows 118, pushing [/7] would change the value to 16;
// pushing [/7] again would change the value to 2.
let divA (a:string) (screen:string)  =
    let si = int screen
    let sa = int a
    let v = si / sa
    $"{v}"

// [A->B]: When pressed, replaces all instances of A in the displayed value with
// B. If the screen currently shows 101, pushing [1->8] would change the value
// to 808. If the screen currently shows 0, pushing [0->8] would change the
// value to 8.
let subAB (a:string) (b:string) (screen:string) =
    screen.Replace(a, b)

// [oct]: When pressed, replaces the displayed value with the digits of its
// octal representation. If the screen currently shows 123, pushing [oct] would
// change the value to 173; pushing [oct] a second time would change the value
// to 255.
let oct (screen:string) =
    sprintf "%o" (int screen)

// [bksp]: When pressed, removes the rightmost digit of the displayed value. (If
// the displayed value only had one digit, the value becomes 0 instead.) If the
// screen currently shows 26, pushing [bksp] would change the value to 2;
// pushing [bksp] a second time would change the value to 0, and pushing [bksp]
// again would leave the value as 0.
let bksp (screen:string) =
    if screen.Length = 1 then
        "0"
    else
        screen.Substring(0, screen.Length - 1)


let myInput = "[0->2] [bksp] [4] [oct] [1->9] [/2] [*8] [*5] [9]"

let ops = [
    subAB "0" "2";
    bksp;
    appendA "4";
    oct;
    subAB "1" "9";
    divA "2";
    multA "8";
    multA "5";
    appendA "9"
]

let step (ops:list<string->string>) screen =
    ops
    |> List.map (fun f -> f screen)
    |> Set.ofList

let part1 =
    let mutable allvalues = Set.add "0" Set.empty
    let mutable newvalues = Set.add "0" Set.empty
    for i in {0..2} do
        newvalues <- newvalues |> Set.toSeq |> Seq.map (step ops) |> Set.unionMany
        newvalues <- Set.difference newvalues allvalues
        allvalues <- Set.union newvalues allvalues
    allvalues |>  Seq.sumBy int


let noMoreThan4 (op:string->string) (screen:string) =
    let v = op screen
    if v.Length > 4 then screen else v

let p2ops = ops |> List.map noMoreThan4

let part2 =
    let mutable allvalues = Set.add "0" Set.empty
    let rec lop values =
        if Set.isEmpty values then
            allvalues
        else
            let newvalues = values |> Set.toSeq |> Seq.map (step p2ops) |> Set.unionMany
            let newvalues = Set.difference newvalues allvalues
            allvalues <- Set.union newvalues allvalues
            lop newvalues
    lop (Set.add "0" Set.empty) |> Seq.sumBy int
