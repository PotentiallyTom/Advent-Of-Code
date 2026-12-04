open System.IO

let GetInput (filePath : string) : string array =
    File.ReadAllLines filePath

let OffsetView (barcode : string) (period : int) (offset : int): char seq = 
    seq {
        let mutable head = offset
        while head < barcode.Length do
            yield barcode[head]
            head <- head + period
    }

let AreSameOrQuestion (values : char seq) : bool = 
    let distinct = 
        values 
        |> Seq.where (fun c -> c <> '?')
        |> Seq.distinct
        |> Seq.length
    distinct = 1 || distinct = 0

let TryPeriod (barcode : string) (length : int) : bool = 
    if length = barcode.Length then true else

    let GenerateOffset : int -> char seq = OffsetView barcode length
    seq {0..length}  
    |> Seq.map GenerateOffset
    |> Seq.map AreSameOrQuestion
    |> Seq.exists (fun x -> x = false)
    |> not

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