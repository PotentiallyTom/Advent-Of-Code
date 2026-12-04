open System.IO

let GetInput (filePath : string) : string array =
    File.ReadAllLines filePath

let OffsetView (barcode : string) (period : int) (offset : int): char seq = 
    seq { for i in offset .. period .. barcode.Length - 1 -> barcode[i] }

let AreSameOrQuestion (values : char seq) : bool = 
    let distinct = 
        values 
        |> Seq.where (fun c -> c <> '?')
        |> Seq.distinct
        |> Seq.length
    distinct <= 1

let TryPeriod (barcode : string) (length : int) : bool = 
    if length = barcode.Length then true else

    let GenerateOffset : int -> char seq = OffsetView barcode length
    seq {0..length}  
    |> Seq.map GenerateOffset
    |> Seq.map AreSameOrQuestion
    |> Seq.forall id

let GetPeriod (barcode : string) : int = 
    seq {1..barcode.Length} 
    |> Seq.find (TryPeriod barcode)

let Part1 (input : string array) : int =
    input |> Array.sumBy GetPeriod

let Part2 (input : string array) : int = 
    input
    |> String.concat ""
    |> GetPeriod

let Input = GetInput "input"

Part1 Input |> printfn "Part 1: %i"
Part2 Input |> printfn "Part 2: %i"