// This was my first attempt with recursion, it was overcomplicated.
// Although worked for part 1, it was way too slow for part 2.
// A much simpler and faster solution is in 04-perilous-pier.fsx
open System.IO

let input = File.ReadAllLines "04-perilous-pier-input.txt"

let isSolution (spec : string) (inst : string) =
    seq { (String.length inst)..(String.length spec - 1) }
    |> Seq.forall 
           (fun i -> spec[i] = '?' || spec[i] = inst[i % (String.length inst)])

let allChars = ['r'; 'o'; 'y'; 'g'; 'b'; 'v']

let canBeSolutionLength (spec : string) n =
    seq { 0..n }
    |> Seq.forall (fun i -> seq { i..n..(String.length spec - 1) }
                            |> Seq.map (fun j -> spec[j])
                            |> Seq.filter (fun c -> c <> '?')
                            |> Seq.distinct
                            |> Seq.length = 1)

let canBeSolution (spec : string) c pos =
    seq {(pos + pos + 1)..(pos + 1)..(String.length spec - 1)}
    |> Seq.forall (fun p -> spec[p] = '?' || spec[p] = c)

let rec minLength (spec : string) prefix =
    let cur = spec[(String.length prefix)]
    let candidates = 
        if cur = '?'
        then allChars
        else [cur]

    candidates
    |> List.map (fun c ->
           let prefix = prefix + (string c)
           if canBeSolution spec c (String.length prefix - 1)
           then if isSolution spec prefix
                then String.length prefix
                else minLength spec prefix
           else minLength spec prefix)
    |> List.min

let result1 = input
              |> Array.map (fun s -> minLength s "")
              |> Array.sum
