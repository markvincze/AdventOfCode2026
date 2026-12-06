open System
open System.IO

let lines = File.ReadAllLines "06-obscured-airfield-input.txt"

let addConnections grid a bs =
    Map.change
        a
        (fun t -> match t with
                  | None -> bs |> Set.ofArray |> Some
                  | Some t -> Set.union t (bs |> Set.ofArray) |> Some)
        grid

let parse (line : string) (grid : Map<int, Set<int>>) =
    let [|aStr; bStr|] = line.Split "-"
    let a, bs = Int32.Parse aStr, bStr.Split "," |> Array.map Int32.Parse
    let grid = addConnections grid a bs
    bs |> Array.fold
              (fun grid b -> addConnections grid b [| a |])
              grid

let grid =
    Array.fold
        (fun grid line -> parse line grid)
        Map.empty<int, Set<int>>
        lines

let removeLight (grid : Map<int, Set<int>>) l =
    grid
    |> Seq.filter (fun kvp -> kvp.Key <> l)
    |> Seq.map (fun kvp -> kvp.Key, (kvp.Value |> Set.filter (fun v -> v <> l)))
    |> Map.ofSeq

let peel (grid : Map<int, Set<int>>) =
    grid
    |> Seq.filter (fun kvp -> Set.count kvp.Value <= 3)
    |> Seq.map (fun kvp -> kvp.Key)
    |> Seq.fold
           removeLight
           grid

let rec peelUntilOne (grid : Map<int, Set<int>>) =
    if Map.count grid = 1
    then grid
    else peelUntilOne (peel grid)

let center = peelUntilOne grid

let result1 = (Seq.head center).Key











