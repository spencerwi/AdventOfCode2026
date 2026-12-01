module Lib

type ContainerId = int64
type PuzzleInput = ContainerId list

module Puzzle = begin

    let parse_input (input : string seq) : PuzzleInput =
        input 
        |> List.ofSeq
        |> List.map int64

    let solve (input : PuzzleInput) : (int64 * int64) =
        let frequenciesDesc = 
            input
            |> List.countBy id
            |> List.sortByDescending (fun (_, count) -> count)
        in
        let most_frequent =
            frequenciesDesc
            |> List.take 3
            |> List.map (fun (containerId, _) -> containerId)
        in
        let least_frequent = 
            frequenciesDesc
            |> List.rev
            |> List.take 3
            |> Seq.map (fun (containerId, _) -> containerId)
        in
        let multiply lst =
            Seq.fold (*) 1L lst
        in
        (multiply most_frequent, multiply least_frequent)
end
