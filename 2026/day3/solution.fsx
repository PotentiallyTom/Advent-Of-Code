open System.IO

let GetInput (filePath : string) : (int * int) * (int * int) Set  =
    let arr : string array = File.ReadAllLines filePath
    let mutable outputSet : (int * int) Set = Set.empty
    for lineIdx in 0..arr.Length - 1 do
        for charIdx in 0..arr[lineIdx].Length - 1 do
            if arr.[lineIdx].[charIdx] = '#' then 
                outputSet <- outputSet.Add (charIdx, lineIdx)
    (arr.[0].Length, arr.Length), outputSet 

let GetOppositeGridCoords (gridSize : int * int) (startingPoint : int * int) : (int * int) seq = 
    seq {
        let mutable oppositeGridCoord = startingPoint
        while fst oppositeGridCoord < fst gridSize && snd oppositeGridCoord < snd gridSize do
            oppositeGridCoord <- fst oppositeGridCoord + 1, snd oppositeGridCoord + 1
            yield oppositeGridCoord   
    }

let HowManySquaresIsPointTopLeftOf (gridSize : int * int) (points : (int * int) Set) (startingPoint : int * int) : int = 
    GetOppositeGridCoords gridSize startingPoint 
    |> Seq.where (fun (x, y) -> points.Contains(x,y) && points.Contains(fst startingPoint,y) && points.Contains(x, snd startingPoint))
    |> Seq.length

let IsThisEdgeTopRightMostOfSquare (points : (int * int) Set) (edge : (int * int) * (int * int)) : bool =
    let x1, y1 = fst edge
    let x2, y2 = snd edge

    let xDiff = x2 - x1
    let yDiff = y2 - y1

    points.Contains (x1 + yDiff, y1 - xDiff) && points.Contains (x2 + yDiff, y2 - xDiff)



let (*) (s1 : 'a seq) (s2 : 'b seq) : ('a * 'b) seq = 
    seq {
        for a in s1 do 
            for b in s2 do 
                yield a,b
    }
let Part1 (gridSize : int * int) (input : (int * int) Set) : int = 
    input
    |> Set.toSeq
    |> Seq.map (HowManySquaresIsPointTopLeftOf gridSize input)
    |> Seq.sum

let Part2 (gridSize : int * int) (input : (int * int) Set) : int = 
    let cartProd = 
        input * input 
        |> Seq.where (fun ((x1, y1), (x2, y2)) -> y1 > y2 && x1 > x2) // prevents quad-counting each square
        |> Seq.where (fun (a,b) -> a <> b)

    let diagonalSum = 
        cartProd 
        |> Seq.where (IsThisEdgeTopRightMostOfSquare input)
        |> Seq.length

    let straightSum = Part1 gridSize input
    diagonalSum + straightSum
    

let GridSize, Input = GetInput "input"

Part1 GridSize Input |> printfn "Part 1: %i"
Part2 GridSize Input |> printfn "Part 2: %i"