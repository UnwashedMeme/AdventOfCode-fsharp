module Aoc.Common.Tests.InputTests

open Expecto
open Aoc.Common

[<Tests>]
let tests =
    testList "Input" [
        testCase "parseInts parses integer lines" <| fun _ ->
            let result = AocInput.parseInts [ "1"; "-2"; "42" ] |> Seq.toList
            Expect.equal result [ 1; -2; 42 ] "Should parse each string as an int"
    ]
