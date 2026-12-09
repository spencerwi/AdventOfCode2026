module Tests
open Lib.Puzzle
open Lib.Printing

open FsUnit
open NUnit.Framework

let sample_input_raw = """
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"""

let sample_input = sample_input_raw.Trim().Split "\n"

[<TestFixture>]
type ``Printing module tests`` ()=

    static member printingExampleCases = [
        TestCaseData(
            "rgb",
            "?????",
            "rgbrg"
        ).SetName("repeat 1.5 times")
        TestCaseData(
            "rgb",
            "?",
            "r"
        ).SetName("print just first letter")
        TestCaseData(
            "roy",
            "?????????",
            "royroyroy"
        ).SetName("repeat 3 full times")
    ]

    [<Test>]
    [<TestCaseSource("printingExampleCases")>]
    member _.``Printing a set of instructions should work`` (instructionsStr : string, barcodeStr : string, expectedResult : string)=
        let instructions = Instructions.make instructionsStr in
        let barcode = Barcode.make barcodeStr in
        instructions.printToMatchingLength barcode
        |> should equal expectedResult

    static member barcodeMatchingExampleCases = [
        TestCaseData("rgb", "?", true)
        TestCaseData("rgb", "?????", true)
        TestCaseData("o", "?o???????", true)
        TestCaseData("rgb", "?o???????", false)
        TestCaseData("r", "?o???????", false)
        TestCaseData("bg", "??bg?v??", false)
        TestCaseData("bvbg", "??bg?v??", true)
    ]

    [<Test>]
    [<TestCaseSource("barcodeMatchingExampleCases")>]
    member _.``Matching a set of instructions against a barcode should work`` (instructionsStr : string, barcodeStr : string, expectedResult : bool)=
        let instructions = Instructions.make instructionsStr in
        let barcode = Barcode.make barcodeStr in
        instructions.matches barcode
        |> should equal expectedResult

    static member minimalInstructionsExampleCases = [
        TestCaseData("rgbrgbrgbr", 3)
        TestCaseData("?rv", 2)
        TestCaseData("o??v???y", 5)
        TestCaseData("??bg?v??", 4)
        TestCaseData("??b?????", 1)
        TestCaseData("???", 1)
    ]

    [<Test>]
    [<TestCaseSource("minimalInstructionsExampleCases")>]
    member _.``It can find a minimal set of printing instructions for a given barcode`` (barcodeStr : string, expectedResultLength : int)=
        let barcode = Barcode.make barcodeStr in
        minimalInstructionLengthFor barcode
        |> should equal expectedResultLength

[<TestFixture>]
type ``Tests for solution`` ()=
    [<Test>]
    member _.``It should solve part 1`` ()=
        part1 sample_input
        |> should equal 16

    [<Test>]
    member _.``It should solve part 2`` ()=
        part2 sample_input
        |> should equal 16
