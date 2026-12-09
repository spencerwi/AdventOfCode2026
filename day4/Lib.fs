module Lib
open System

module Printing = begin
    type Barcode = {
        input : string
    }
        with 
            static member make (input : string) : Barcode = 
                {input = input.Trim()}

            member this.nonWildcardCharacters : Set<char> =
                this.input
                |> Set.ofSeq 
                |> Set.filter ((<>) '?')

    type Instructions = {
        sequence : string
    }
        with 
            static member make (sequence : string) : Instructions =
                {sequence = sequence.Trim()}

    let minimalInstructionLengthFor (barcode : Barcode) : int =
        // if there's all wildcards or wildcards and 1 char, easy, 1 char
        if barcode.nonWildcardCharacters.Count <= 1 then 
            1
        else
            // Otherwise, let's look for the longest repeating sequence of length >= 2
            //  the way we find this is by slicing the barcode into chunks of various sizes 
            //  then lining up the columns and seeing if they match.
            // So like, for "rgbr?brg", a slicing of size 3 would work:
            //    rgb
            //    r?b
            //    rg
            // If you look at these column-wise, you get:
            //    r r r
            //    g ? g
            //    b b
            // and since ? matches anything, that means this pattern works.
            // 
            // This works on the basic assumption that *all* our barcodes either 
            //  are the result of repeating patterns of length < barcode.input.length
            //  or else can only be printed by Instructions of the same exact length
            let mutable size = 1 in
            let mutable found = false in
            while not found && size < barcode.input.Length do begin
                size <- size + 1
                // slice out our windows: 
                //  "rgbr?brg" -> [[|"r"; "g"; "b"|]; [|"r"; "?"; "b"|]; [|"r"; "g"|]]
                let (subsequences : char array seq) = 
                    barcode.input
                    |> Seq.chunkBySize size
                in
                // then transpose them into columns:
                //  [["r"; "r"; "r"]; ["g"; "?"; "g"]; ["b"; "b"]]
                let (columns : char seq seq) = 
                    subsequences
                    |> Seq.transpose 
                in
                // then check if all the columns match
                // (which is to say, after removing wildcards, they have <= 1 distinct element)
                // (the <= is in case some columns happen to have *only* wildcards)
                found <-
                    columns
                    |> Seq.map (fun column -> 
                        column
                        |> Set.ofSeq 
                        |> Set.filter ((<>) '?')
                    )
                    |> Seq.forall (fun distinctCharsInColumn -> distinctCharsInColumn.Count <= 1)
            end;
            size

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
