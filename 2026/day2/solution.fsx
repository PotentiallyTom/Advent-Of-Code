open System.IO

let charList = ['r', 0 ;'o', 1 ;'y', 2 ;'g', 3 ;'b', 4 ; 'v', 5 ] 
let charVals : Map<char, int> = charList |> Map.ofList
let charPart2Ordering : Map<char,int>  = 
    charList 
    |> List.map (fun (c, v) -> if c = 'r' then c, -6 else c, -v) 
    |> Map.ofList

let (%%) a b = 
    let modded : int = a % b
    if modded < 0 then 
        modded + b
    else 
        modded

let GetInput (filePath : string) : char array =
    (File.ReadAllText filePath).Trim().ToCharArray()

let GetNextPos (currentPos : int) (nextCharacter : char) : int =
    let diff = (charVals.[nextCharacter] - currentPos % 6) %% 6
    if diff = 0 then 
        currentPos + 6
    else 
        currentPos + diff

let Part1 (input : char array) : int = 
    input |> Array.fold GetNextPos 0

let Part2 (input : char array) : int = 
    input 
    |> Array.sortBy (fun x -> charPart2Ordering[x])
    |> Part1

let Input = GetInput "input.txt"

Part1 Input |> printfn "Part 1: %i"
Part2 Input |> printfn "Part 2: %i"