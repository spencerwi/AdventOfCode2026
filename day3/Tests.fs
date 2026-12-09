module Tests
open Lib
open Lib.Puzzle

open FsUnit
open NUnit.Framework

let sample_input_raw = """
.....
.....
.##..
.##..
.....
"""

let sample_input = sample_input_raw.Trim().Split "\n"

[<TestFixture>]
type ``Parsing Tests`` ()=
    static member parsingExamples = [
        TestCaseData(
            """
            .....
            .....
            .##..
            .##..
            .....
            """,
            { trees = Set.ofSeq [
                {row = 2; col = 1}
                {row = 2; col = 2}
                {row = 3; col = 1}
                {row = 3; col = 2}
            ]}
        ).SetName("One clustered square")
        TestCaseData(
            """
            #.#.#
            .....
            #.#.#
            .....
            #.#.#
            """,
            { trees = Set.ofSeq [
                {row = 0; col = 0}
                {row = 0; col = 2}
                {row = 0; col = 4}
                {row = 2; col = 0}
                {row = 2; col = 2}
                {row = 2; col = 4}
                {row = 4; col = 0}
                {row = 4; col = 2}
                {row = 4; col = 4}
            ]}
        ).SetName("Tree every other square")
    ]

    [<Test>]
    [<TestCaseSource("parsingExamples")>]
    member _.``It should parse input`` (inputStr : string, expectedResults : Forest) =
        inputStr
        |> _.Trim()
        |> _.Split("\n")
        |> parse_input 
        |> should equal expectedResults

[<TestFixture>]
type ``Tests for solution`` ()=
    let parsed_input = parse_input sample_input

    static member part1Examples = [
        TestCaseData(
            """
            .....
            .....
            .##..
            .##..
            .....
            """,
            1
        ).SetName("One clustered square")
        TestCaseData(
            """
            #.#.#
            .....
            #.#.#
            .....
            #.#.#
            """, 
            5
        ).SetName("5 squares")
    ]

    [<Test>]
    [<TestCaseSource("part1Examples")>]
    member _.``It should solve part 1`` (inputStr : string, expectedSquareCount : int) =
        let parsed_input = 
            inputStr
            |> _.Trim()
            |> _.Split("\n")
            |> parse_input 
        in
        part1 parsed_input
        |> should equal expectedSquareCount

    static member part2Examples = [
        TestCaseData(
            """
            #...#
            .....
            .....
            .....
            #...#
            """,
            1
        ).SetName("One simple square")
        TestCaseData(
            """
            .#...
            ....#
            .....
            #....
            ...#.
            """, 
            1
        ).SetName("1 square rotated a bit")
    ]

    [<Test>]
    [<TestCaseSource("part2Examples")>]
    member _.``It should solve part 2`` (inputStr : string, expectedSquareCount : int) =
        let parsed_input = 
            inputStr
            |> _.Trim()
            |> _.Split("\n")
            |> parse_input 
        in
        part2 parsed_input
        |> should equal expectedSquareCount
