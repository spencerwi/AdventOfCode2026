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
        sample_input |> parse_input |> should equal [| Orange; Blue; Blue; Violet; Blue |]

[<TestFixture>]
type ``Robot tests``() =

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
    [<TestCaseSource("furthestAwayTestCases")>]
    member _.``furthestAway should work properly`` (start : Waypoint, options: Set<Waypoint>, expectedFurthestAway : Waypoint) =
        start.furthestAway options
        |> should equal expectedFurthestAway

    [<Test>]
    member _.``in-order step picker should pick the step and update the program correctly`` ()=
        StepPickers.inOrder Red [|Yellow; Violet|]
        |> should equal (Yellow, [|Violet|])

    static member furthestAwayStepPickerTestCases =
        [
            TestCaseData(Red, [|Red; Yellow; Blue; Red; Yellow; Blue|], Red, [|Yellow; Blue; Red; Yellow; Blue|])
            TestCaseData(Red, [|Yellow; Blue; Red; Yellow; Blue|], Red, [|Yellow; Blue; Yellow; Blue|])
            TestCaseData(Red, [|Yellow; Blue; Yellow; Blue|], Blue, [|Yellow; Yellow; Blue|])
            TestCaseData(Blue, [|Yellow; Yellow; Blue|], Blue, [|Yellow; Yellow|])
            TestCaseData(Blue, [|Yellow; Yellow|], Yellow, [|Yellow|])
            TestCaseData(Yellow, [|Yellow|], Yellow, [||])
        ]

    [<Test>]
    [<TestCaseSource("furthestAwayStepPickerTestCases")>]
    member _.``furthest-away step picker should pick the step and update the program correctly`` (current : Waypoint, program : Program, expectedNextStep : Waypoint, expectedUpdatedProgram) =
        StepPickers.jumpToFurthestAway current program
        |> should equal (expectedNextStep, expectedUpdatedProgram)


    [<Test>]
    member _.``should construct a State properly``() =
        State.make (parse_input sample_input)
        |> should
            equal
            {
                program = [| Orange; Blue; Blue; Violet; Blue |]
                currentWaypoint = Red
                distanceTraveled = 0
            }

    [<Test>]
    member _.``should step a state with in-order consumption properly``() =
        let initialState = State.make (parse_input sample_input) in

        initialState.next StepPickers.inOrder 
        |> should
            equal
            (Some
                {
                    program = [| Blue; Blue; Violet; Blue |]
                    currentWaypoint = Orange
                    distanceTraveled = 1
                })

    [<Test>]
    member _.``should run a state to completion with in-order consumption correctly ``() =
        let initialState = State.make (parse_input sample_input) in

        initialState.runProgram StepPickers.inOrder 
        |> should
            equal
            {
                program = [||]
                currentWaypoint = Blue
                distanceTraveled = 16
            }

    [<Test>]
    member _.``should step a state with furthest-away consumption properly``() =
        let initialState = State.make [|Red; Yellow; Blue; Red; Yellow; Blue|]

        initialState.next StepPickers.jumpToFurthestAway
        |> should equal
            (Some
                {
                    program = [| Yellow; Blue; Red; Yellow; Blue |]
                    currentWaypoint = Red
                    distanceTraveled = 6
                })

    [<Test>]
    member _.``should run a state to completion with furthest-away consumption correctly ``() =
        let initialState = State.make [|Red; Yellow; Blue; Red; Yellow; Blue|]

        initialState.runProgram StepPickers.jumpToFurthestAway 
        |> should equal
            {
                program = [||]
                currentWaypoint = Yellow
                distanceTraveled = 32
            }


[<TestFixture>]
type ``Tests for solution``() =

    [<Test>]
    member _.``It should solve part 1``() = 
        parse_input ["obbvb"]
        |> part1  
        |> should equal 16


//    [<Test>]
//    member _.``It should solve part 2``() =
//        parse_input ["rybryb"]
//        |> part2  
//        |> should equal 32
