#nowarn FS0025
open System
open System.IO

type Specification =
    | At of int * int
    | From of (int * int) * string
    | Between of string * string

type Instruction = {
    target : string
    spec : Specification }

let lines = File.ReadAllLines "07-lava-flows-input.txt"

// A is at 10606,13707
// B is +17,-161 from A
// C is between F and D
let parse (line : string) =
    let target = line.Split " " |> Array.head
    let spec = line.Substring (line.IndexOf " is " + 4)
    if spec.StartsWith "at "
    then let [|x; y|] = (spec.Substring 3).Split "," |> Array.map Int32.Parse
         { target =  target; spec = At (x, y) }
    else if spec.Contains " from "
    then let [|pos; from|] = spec.Split " from "
         let [|x; y|] = pos.Split "," |> Array.map Int32.Parse
         { target =  target; spec = From ((x, y), from) }
     else let [|a; b|] = (spec.Substring 8).Split " and "
          { target =  target; spec = Between (a, b) }

let instructions =
    lines
    |> Array.map parse
    |> Array.map (fun i -> i.target, i.spec)
    |> Map.ofArray



let rec findPos instructions target =
    printfn "Getting instruction for %s" target
    let s = Map.find target instructions
    match s with 
    | At (x, y) -> x, y
    | From ((x, y), b) -> let bx, by = findPos instructions b
                          bx + x, by + y
    | Between (a, b) -> let ax, ay = findPos instructions a
                        let bx, by = findPos instructions b
                        (ax + bx) / 2, (ay + by) / 2

let result1 = findPos instructions "SHOVEL"
let result2 = findPos instructions "X"





