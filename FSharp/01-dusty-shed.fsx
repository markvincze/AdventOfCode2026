open System
open System.IO

let nums = File.ReadAllLines "01-dusty-shed-input.txt"
           |> Array.map Int32.Parse

//let numCounts =
//    Array.fold
//        (fun m n -> Map.change
//                        n
//                        (fun v -> match v with
//                                  | Some v -> Some (v + 1)
//                                  | None -> Some 1)
//                        m)
//        Map.empty<int, int>
//        nums

// This is nicer :)
let numCounts =
    Array.countBy
        id
        nums
    |> Map.ofArray

let result1 =
    numCounts
    |> Map.toSeq
    |> Seq.sortByDescending snd
    |> Seq.take 3
    |> Seq.map fst
    |> Seq.fold (*) 1

let result2 =
    numCounts
    |> Map.toSeq
    |> Seq.sortBy snd
    |> Seq.take 3
    |> Seq.map fst
    |> Seq.fold (*) 1
