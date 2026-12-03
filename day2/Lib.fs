module Lib
open System.Collections.Generic

module Robot = begin
    type Waypoint = 
      | Red 
      | Orange
      | Yellow
      | Green
      | Blue
      | Violet
        with 
            static member parse = function
                | 'r' -> Red
                | 'o' -> Orange
                | 'y' -> Yellow
                | 'g' -> Green
                | 'b' -> Blue
                | 'v' -> Violet
                | other -> failwith ("Unrecognized waypoint color: " + other.ToString())

            static member values = [Red; Orange; Yellow; Green; Blue; Violet]

            static member trailSequence = 
                let baseSequence = Waypoint.values in
                Seq.initInfinite (fun i -> baseSequence.[i % baseSequence.Length])

            static member distanceBetween =
                let mutable memo = new Dictionary<(Waypoint * Waypoint), int>() in 
                (fun start finish ->
                    if memo.ContainsKey (start, finish) then memo[(start, finish)] 
                    else 
                        let value = 
                            if start = finish then 6
                            else
                                let trailFromStart = 
                                    Waypoint.trailSequence 
                                    |> Seq.skipWhile ((<>) start)
                                let distanceToNext = 
                                    trailFromStart
                                    |> Seq.findIndex ((=) finish)
                                in distanceToNext
                        in
                        memo.Add((start, finish), value);
                        value)

            member this.furthestAway (choices : Set<Waypoint>) =
                choices
                |> Seq.maxBy (fun other -> Waypoint.distanceBetween this other)
                

    type Program = Waypoint list
    let maximizeSteps (program : Program) : Program =
        // Since we always start on a Red waypoint, the longest first jump we can make is to Red.
        // From there, the longest jump we can make would always be to go to the same color again,
        //  or failing that, to go to the color that's the fewest steps backwards in the cycle.
        // So we want to put all the steps of the same color together, only changing color when 
        //  we run out of the current color, and at that point, picking the one that's "closest" in the cycle.

        // That rule, plus the fact of starting on Red, actually gives us a predictable consistent sort order:
        let sortOrderKey = function
            | Red -> 1 // Red -> Red is the biggest jump
            | Violet -> 2 // Red -> Violet is the next biggest, and Violet -> Violet is the biggest from there
            | Blue -> 3 // Red -> Blue is the 3rd biggest for Red, the second biggest for Violet (once we've used all the reds and can only be coming from a Violet, it'd be the biggest), and so on...
            | Green -> 4 
            | Yellow -> 5
            | Orange -> 6
        in
        program
        |> List.sortBy sortOrderKey 

    type StepPicker = Waypoint -> Program -> (Waypoint * Program)
    module StepPickers = begin
        let inOrder (current : Waypoint) = function
            | [||] -> (current, [||])
            | program -> (program[0], Array.skip 1 program)

        let jumpToFurthestAway (current : Waypoint) = function
            | [||] -> (current, [||])
            | program -> 
                let furthestAway = 
                    program
                    |> Set.ofArray 
                    |> current.furthestAway
                in
                let indexOfThatChoice = Array.findIndex ((=) furthestAway) program in
                let programHavingConsumedThatChoice = Array.removeAt indexOfThatChoice program in
                (furthestAway, programHavingConsumedThatChoice)
    end
    type State = {
        program : Program
        currentWaypoint : Waypoint
        distanceTraveled : int
    }
        with 
            static member make (program : Program) = 
                {
                    program = program
                    currentWaypoint = Red
                    distanceTraveled = 0
                }

            member this.next() =
                match this.program with
                | [] -> None
                | nextWaypoint::updatedProgram ->
                    let distanceForThisStep = 
                        Waypoint.distanceBetween this.currentWaypoint nextWaypoint 
                    in
                    Some {
                        program = updatedProgram;
                        currentWaypoint = nextWaypoint;
                        distanceTraveled = this.distanceTraveled + distanceForThisStep
                    }


            member this.runProgram (): State =
                let mutable current = this in
                let mutable next = current.next ()
                while Option.isSome next do begin
                    current <- Option.get next
                    next <- current.next ()
                end;
                current

end

module Puzzle = begin
    type Input = Robot.Program

    let parse_input (lines : string seq) : Input =
        lines 
        |> Seq.head
        |> Seq.map Robot.Waypoint.parse
        |> List.ofSeq 

    let part1 (input: Input) =
        let initialState = Robot.State.make input in
        let finalState = initialState.runProgram() in 
        finalState.distanceTraveled

    let part2 (input: Input) =
        let initialState = Robot.State.make input in
        let programRearranged = {initialState with program = Robot.maximizeSteps initialState.program} in
        let finalState = programRearranged.runProgram() in
        finalState.distanceTraveled
end
