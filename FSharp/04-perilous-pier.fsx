open System.IO

let input = File.ReadAllLines "04-perilous-pier-input.txt"

let canBeSolvedWith (spec : string) n =
    seq { 0..n - 1 }
    |> Seq.forall
           (fun i ->
               (seq { i..n..(String.length spec - 1) }
               |> Seq.map (fun j -> spec[j])
               |> Seq.filter (fun c -> c <> '?')
               |> Seq.distinct
               |> Seq.length) <= 1)

let minSolLength (spec : string) =
    seq { 1..(String.length spec) }
    |> Seq.find (canBeSolvedWith spec)

let result1 = input
              |> Array.map minSolLength
              |> Array.sum

let cInput = input |> String.concat ""

let result2 = minSolLength cInput
