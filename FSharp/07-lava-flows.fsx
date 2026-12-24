#nowarn FS0025
open System
open System.IO

type Specification =
    | At of int * int
    | From of (int * int) * string
    | Between of string * string
    | OnEdge of string * string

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

let generateSpecs ins =
    match ins.spec with
    | From ((x, y), b) -> [(ins.target, ins.spec)
                           (b, From ((-x, -y), ins.target))]
    | Between (a, b) -> [(ins.target, ins.spec)
                         (a, OnEdge (ins.target, b))
                         (b, OnEdge (ins.target, a))]
    | _ -> [(ins.target, ins.spec)]

let addSpecs ts coll =
    ts
    |> List.fold
           (fun c (t, s) ->
                Map.change
                    t
                    (fun ss -> match ss with
                               | Some ss -> Some (Set.add s ss)
                               | None -> Some (Set.singleton s))
                    c)
           coll

let instructions =
    lines
    |> Array.map parse
    |> Array.fold
           (fun is i -> addSpecs (generateSpecs i) is)
           // (fun is i -> addSpecs ([(i.target, i.spec)]) is)
           Map.empty<string, Set<Specification>>
    // |> Array.map (fun i -> i.target, i.spec)
    // |> Map.ofArray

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
    | OnEdge (a, b) -> let ax, ay = findPos instructions a
                       let bx, by = findPos instructions b
                       (2 * ax - bx), (2 * ay - by)

let rec findPos2 instructions seen target =
    Set.difference (Map.find target instructions) seen
    |> Seq.tryPick
            (fun s ->
                printfn "Trying to get the position of %A" s
                match s with
                | At (x, y) -> Some (x, y)
                | From ((x, y), b) -> match findPos2 instructions (Set.add s seen) b with
                                      | Some (bx, by) -> Some (bx + x, by + y)
                                      | None -> None
                | Between (a, b) -> let ap = findPos2 instructions (Set.add s seen) a
                                    let bp = findPos2 instructions (Set.add s seen) b
                                    match ap, bp with
                                    | Some (ax, ay), Some (bx, by) -> Some ((ax + bx) / 2, (ay + by) / 2)
                                    | _ -> None
                | OnEdge (a, b) -> let ap = findPos2 instructions (Set.add s seen) a
                                   let bp = findPos2 instructions (Set.add s seen) b
                                   match ap, bp with
                                   | Some (ax, ay), Some (bx, by) -> Some ((2 * ax - bx), (2 * ay - by))
                                   | _ -> None
            )

// ax = (bx + cx) / 2
// bx = 2ax - cx
// cx = 2ax - bx

// 2 5 8

// let result1 = findPos instructions "SHOVEL"
// let result2 = findPos instructions "X"

let result1 = findPos2 instructions Set.empty<Specification> "SHOVEL"
// let result2 = findPos instructions "X"





