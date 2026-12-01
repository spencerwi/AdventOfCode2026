module Tests
open Lib.Puzzle

open FsUnit
open NUnit.Framework

// Six distinct container IDs, whose frequencies are 10 -> 6, 20 -> 5,
// 30 -> 4, 40 -> 3, 50 -> 2, 60 -> 1, so that both the "top three" and
// "bottom three" choices are unambiguous.
let sample_input_raw = """
10
10
10
10
10
10
20
20
20
20
20
30
30
30
30
40
40
40
50
50
60
"""

let sample_input = sample_input_raw.Trim().Split "\n"

[<TestFixture>]
type ``Parsing Tests`` ()=
    [<Test>]
    member _.``It should parse input`` ()=
        parse_input sample_input
        |> should equal [
            10L
            10L
            10L
            10L
            10L
            10L
            20L
            20L
            20L
            20L
            20L
            30L
            30L
            30L
            30L
            40L
            40L
            40L
            50L
            50L
            60L
        ]

[<TestFixture>]
type ``Tests for solution`` ()=
    let parsed_input = parse_input sample_input

    [<Test>]
    member _.``It should solve both parts`` ()=
        solve parsed_input
        // most frequent three are 10, 20, 30; least frequent three are 60, 50, 40
        |> should equal (6000L, 120000L)
