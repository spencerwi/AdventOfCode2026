module Tests

open Lib.Puzzle
open Lib.Robot

open FsUnit
open NUnit.Framework

let sample_input_raw =
    """
obbvb
"""

let sample_input = sample_input_raw.Trim().Split "\n"

[<TestFixture>]
type ``Parsing Tests``() =
    [<Test>]
    member _.``It should parse input``() =
        sample_input |> parse_input |> should equal [ Orange; Blue; Blue; Violet; Blue ]

[<TestFixture>]
type ``Robot tests``() =

    static member maximizeStepsTestCases = [
        TestCaseData([Yellow; Yellow; Red; Violet; Orange; Violet; Blue; Green], [Red; Violet; Violet; Blue; Green; Yellow; Yellow; Orange])
    ]

    [<Test>]
    [<TestCaseSource("maximizeStepsTestCases")>]
    member _.``It should be able to rearrange a program to maximize steps`` (inputProgram : Program, maximized: Program) =
        maximizeSteps inputProgram
        |> should equal maximized


    [<Test>]
    member _.``Trail should work right``() =
        Waypoint.trailSequence
        |> Seq.take 12
        |> should
            equalSeq
            [
                Red
                Orange
                Yellow
                Green
                Blue
                Violet
                Red
                Orange
                Yellow
                Green
                Blue
                Violet
            ]

    static member trailDistanceTestCases =
        [
            TestCaseData(Red, Orange, 1)
            TestCaseData(Red, Yellow, 2)
            TestCaseData(Orange, Green, 2)
            TestCaseData(Red, Violet, 5)
            TestCaseData(Violet, Red, 1)
            TestCaseData(Violet, Blue, 5)
            TestCaseData(Violet, Violet, 6)
        ]

    [<Test>]
    [<TestCaseSource("trailDistanceTestCases")>]
    member _.``Distance should work properly``(start: Waypoint, finish: Waypoint, expectedDistance: int) =
        Waypoint.distanceBetween start finish |> should equal expectedDistance

    static member furthestAwayTestCases =
        [
            TestCaseData(Red, Set.ofList [Orange; Violet], Violet)
            TestCaseData(Red, Set.ofList [Yellow; Orange], Yellow)
            TestCaseData(Red, Set.ofList [Orange; Red], Red)
        ]

    [<Test>]
    member _.``should construct a State properly``() =
        State.make (parse_input sample_input)
        |> should
            equal
            {
                program = [ Orange; Blue; Blue; Violet; Blue ]
                currentWaypoint = Red
                distanceTraveled = 0
            }

    [<Test>]
    member _.``should step a state properly``() =
        let initialState = State.make (parse_input sample_input) in

        initialState.next()
        |> should equal (Some
                {
                    program = [Blue; Blue; Violet; Blue]
                    currentWaypoint = Orange
                    distanceTraveled = 1
                })

    [<Test>]
    member _.``should run a state to completion correctly ``() =
        let initialState = State.make (parse_input sample_input) in

        initialState.runProgram() 
        |> should equal {
                program = []
                currentWaypoint = Blue
                distanceTraveled = 16
            }


[<TestFixture>]
type ``Tests for solution``() =

    [<Test>]
    member _.``It should solve part 1``() = 
        parse_input ["obbvb"]
        |> part1  
        |> should equal 16


    [<Test>]
    member _.``It should solve part 2``() =
        parse_input ["rybryb"]
        |> part2  
        |> should equal 32
