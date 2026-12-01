open System.IO

let GetInputs (filePath : string) : int array =
    File.ReadAllLines filePath
    |> Array.map int

let PartN (sortFunc : int -> 'a) (input : int array) : uint64 =
    input
    |> Array.countBy id
    |> Array.sortBy (snd >> sortFunc)
    |> Array.take 3
    |> Array.fold (fun state (num, _) -> state * uint64 num) 1UL

let Part1 : int array -> uint64 = PartN (~-)
let Part2 : int array -> uint64  = PartN id

let inputs = GetInputs "input.txt"
 
Part1 inputs |> printfn "Part 1: %i"
Part2 inputs |> printfn "Part 2: %i"