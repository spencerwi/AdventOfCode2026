module Lib
open System

type Coordinates = {
    row: int
    col: int
}

type Square = {
    topLeft : Coordinates
    bottomLeft : Coordinates
    topRight : Coordinates
    bottomRight : Coordinates
}

type Direction = 
    | Up
    | Down
    | Left
    | Right

type Forest = {
    trees : Set<Coordinates>
}
    with 
        static member parse (input: string array) : Forest =
           let trimmed =
               input 
               |> Array.map _.Trim()
            in
            let locations = set [
                for (row, line) in Seq.indexed trimmed do
                    for (col, c) in Seq.indexed line do
                        if c = '#' then yield {row = row; col = col}
            ] in
            { trees = locations }

        member this.castRayFrom (start : Coordinates) (direction : Direction) = 
            let isInRay = 
                match direction with
                | Up    -> (fun other -> other.col = start.col && other.row < start.row)
                | Down  -> (fun other -> other.col = start.col && other.row > start.row)
                | Left  -> (fun other -> other.row = start.row && other.col < start.col)
                | Right -> (fun other -> other.row = start.row && other.col > start.col)
            in
            this.trees
            |> Seq.filter isInRay 

        member this.allSquares() : Set<Square> =
            Set.ofSeq (seq {
                for topLeftCandidate in this.trees do
                    for topRightCandidate in this.castRayFrom topLeftCandidate Right do
                        // we're counting squares, not rectangles; all sides are the same length
                        let sideLength = topRightCandidate.col - topLeftCandidate.col in
                        let maybeBottomLeft = {topLeftCandidate with row = topLeftCandidate.row + sideLength}
                        let maybeBottomRight = {topRightCandidate with row = topRightCandidate.row + sideLength}
                        if this.trees.Contains maybeBottomLeft && this.trees.Contains maybeBottomRight then
                            yield ({
                                topLeft = topLeftCandidate
                                topRight = topRightCandidate
                                bottomLeft = maybeBottomLeft
                                bottomRight = maybeBottomRight
                            })
            })


module Puzzle = begin
    type Input = Forest

    let parse_input =
        Forest.parse 

    let part1 (input: Input) =
        input.allSquares().Count

    let part2 (input: Input) =
        "the right answer"
end
