open System
open System.IO

// let input = "obbvb"
// let input = "rybryb"
let input = Array.get (File.ReadAllLines "02-fulminating-input.txt") 0

let colors = Map [
    ('r', 0)
    ('o', 1)
    ('y', 2)
    ('g', 3)
    ('b', 4)
    ('v', 5)
]

let dist (colors : Map<char, int>) cur next =
    let curIx, nextIx = colors[cur], colors[next]
    if nextIx > curIx
    then nextIx - curIx
    else (Map.count colors) - (curIx - nextIx)

let result1 =
    Seq.fold
        (fun (cur, sum) next -> (next, sum + (dist colors cur next)))
        ('r', 0)
        input

// Part 2
let inputArray = input |> Array.ofSeq

let result2 =
    Seq.fold
        (fun (cur, sum, inputArray) _ ->
            let bestIx, bestChar =
                inputArray
                |> Seq.indexed
                |> Seq.sortByDescending (fun c -> dist colors cur (snd c))
                |> Seq.head
            let newInput = Array.removeAt bestIx inputArray
            (bestChar, sum + (dist colors cur bestChar), newInput))
        ('r', 0, inputArray)
        [ 1..(Array.length inputArray) ]
