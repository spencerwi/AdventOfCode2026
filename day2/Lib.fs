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
                

    type Program = Waypoint array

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

            member this.next (stepPicker : StepPicker) =
                if this.program.Length = 0 then None
                else
                    let nextWaypoint, updatedProgram = stepPicker this.currentWaypoint this.program in
                    let distanceForThisStep = 
                        Waypoint.distanceBetween this.currentWaypoint nextWaypoint 
                    in
                    Some {
                        program = updatedProgram;
                        currentWaypoint = nextWaypoint;
                        distanceTraveled = this.distanceTraveled + distanceForThisStep
                    }


            member this.runProgram (stepPicker : StepPicker): State =
                let mutable state = this in
                let mutable next = state.next stepPicker 
                while Option.isSome next do begin
                    state <- Option.get next
                    next <- state.next stepPicker
                end;
                state

end

module Puzzle = begin
    type Input = Robot.Program

    let parse_input (lines : string seq) : Input =
        lines 
        |> Seq.head
        |> Seq.map Robot.Waypoint.parse
        |> Array.ofSeq 

    let part1 (input: Input) =
        let initialState = Robot.State.make input in
        let finalState = 
            initialState.runProgram Robot.StepPickers.inOrder 
        in finalState.distanceTraveled

    let part2 (input: Input) =
        let initialState = Robot.State.make input in
        let finalState = 
            initialState.runProgram Robot.StepPickers.jumpToFurthestAway 
        in finalState.distanceTraveled
end
