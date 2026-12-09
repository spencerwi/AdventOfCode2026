module Lib
open System
open System.Text.RegularExpressions
open System.Collections.Generic

module Printing = begin
    let colorCodes = set ['r'; 'o'; 'y'; 'b'; 'g'; 'v']

    type Barcode = {
        input : string
    }
        with 
            static member make (input : string) : Barcode = 
                {input = input.Trim()}

            member this.asRegex : Regex =
                let dotted = 
                    this.input
                    |> String.map (
                        function 
                        | '?' -> '.'
                        | other -> other
                    )
                in 
                new Regex(dotted)

    type Instructions = {
        sequence : string
    }
        with 
            static member make (sequence : string) : Instructions =
                {sequence = sequence.Trim()}

            member this.printToMatchingLength (barcode : Barcode) : string =
                let targetLength = barcode.input.Length in
                Seq.initInfinite (fun i -> this.sequence[i % this.sequence.Length])
                |> Seq.take targetLength
                |> Seq.map string
                |> String.concat ""
                
            member this.matches (barcode : Barcode) = 
                let printed = this.printToMatchingLength barcode in
                //printfn "Matching '%s' against regex '%A'" printed barcode.asRegex
                barcode.asRegex.IsMatch(printed)

            member this.append (colorCode : char) = 
                {sequence = this.sequence + colorCode.ToString()}

    let minimalInstructionLengthFor (barcode : Barcode) : int =
        // shortcut: if the barcode only has 1 distinct character, that's the only char we need.
        if (set barcode.input).Count = 1 then
            1
        else
            // Let's pair down our search space. If a literal character doesn't appear in the barcode, it's not relevant
            let distinctCharsInBarcode = 
                barcode.input
                |> Set.ofSeq 
                |> Set.filter ((<>) '?')
            in
            // this feels like something where I'd BFS
            let nextStepsFrom (instr : Instructions) : Instructions list =
                distinctCharsInBarcode
                |> Seq.map instr.append 
                |> List.ofSeq 

            // Our PriorityQueue should choose shorter values first
            let mutable queue = new PriorityQueue<Instructions, int>() in

            distinctCharsInBarcode
            |> Set.map string
            |> Set.map Instructions.make
            |> Set.iter (fun i -> queue.Enqueue(i, 1));

            // then keep looping until either something matches 
            let mutable (result : Instructions option) = None in
            while result.IsNone && queue.Count > 0 do begin
                let current = queue.Dequeue() in
                if current.matches barcode then
                    result <- Some current
                else if current.sequence.Length < barcode.input.Length then
                    let nextSteps = nextStepsFrom current in 
                    nextSteps
                    |> Seq.iter (fun next -> queue.Enqueue(next, next.sequence.Length))
                // if the sequence is longer than the barcode, it can't possibly match.
            end
            match result with
            | Some v -> v.sequence.Length
            | None -> barcode.input.Length // worst-case is that you have to use the barcode literally
    
end

module Puzzle = begin
    open Printing
    type Input = string seq

    let part1 (input: Input) =
        input 
        |> Seq.filter (not << String.IsNullOrWhiteSpace)
        |> Seq.map Barcode.make
        |> Seq.map minimalInstructionLengthFor 
        |> Seq.sum

    let part2 (input: Input) =
        input
        |> String.concat ""
        |> String.filter (not << Char.IsWhiteSpace)
        |> Barcode.make 
        |> minimalInstructionLengthFor 
end
