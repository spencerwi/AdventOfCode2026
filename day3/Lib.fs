module Lib
open System

type Vector = {
    dRow : int
    dCol : int
}
    with 
        member this.rotate() : Vector =
            {
                dRow = this.dCol
                dCol = -1 * this.dRow
            }

type Coordinates = {
    row: int
    col: int
}
    with 
        member this.distanceVectorTo (other : Coordinates) =
            {
                dRow = other.row - this.row
                dCol = other.col - this.col
            }

        member this.applyDistanceVector (distanceVector : Vector) =
            {
                row = this.row + distanceVector.dRow
                col = this.col + distanceVector.dCol
            }

// A square is defined as a set of points; the order of them doesn't matter
type Square = Set<Coordinates>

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

        member this.castRayToTheRightFrom (start : Coordinates) = 
            let isInRay other = 
                other.row = start.row && other.col > start.col
            in
            this.trees
            |> Seq.filter isInRay 

        member this.allAlignedSquares() : Set<Square> =
            set [
                for topLeftCandidate in this.trees do
                    for topRightCandidate in this.castRayToTheRightFrom topLeftCandidate do
                        // we're counting squares, not rectangles; all sides are the same length
                        let sideLength = topRightCandidate.col - topLeftCandidate.col in
                        let maybeBottomLeft = {topLeftCandidate with row = topLeftCandidate.row + sideLength}
                        let maybeBottomRight = {topRightCandidate with row = topRightCandidate.row + sideLength}
                        if this.trees.Contains maybeBottomLeft && this.trees.Contains maybeBottomRight then
                            yield (set [
                                topLeftCandidate
                                topRightCandidate
                                maybeBottomLeft
                                maybeBottomRight
                            ])
            ]

        member this.allSquaresIncludingRotations() : Set<Square> = 
            set [
                for topLeftCandidate in this.trees do
                    for topRightCandidate in this.trees do
                        if topLeftCandidate <> topRightCandidate then
                            let distanceVectorToTopRight = 
                                topLeftCandidate.distanceVectorTo topRightCandidate 
                            in 
                            let maybeBottomRight = 
                                let dVector = distanceVectorToTopRight.rotate() in
                                topRightCandidate.applyDistanceVector dVector
                            in
                            let maybeBottomLeft = 
                                let dVector = distanceVectorToTopRight.rotate().rotate() in
                                maybeBottomRight.applyDistanceVector dVector
                            in
                            if (
                                this.trees.Contains maybeBottomRight &&
                                this.trees.Contains maybeBottomLeft
                            ) then
                                yield (set [ 
                                    topLeftCandidate
                                    topRightCandidate
                                    maybeBottomLeft
                                    maybeBottomRight
                                ])
            ]


module Puzzle = begin
    type Input = Forest

    let parse_input =
        Forest.parse 

    let part1 (input: Input) =
        input.allAlignedSquares().Count

    let part2 (input: Input) =
        input.allSquaresIncludingRotations().Count
end
