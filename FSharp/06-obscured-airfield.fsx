open System
open System.IO

type Pos = int * int
type Coords = Map<int, Pos>
type Grid = Map<int, Set<int>>

let lines = File.ReadAllLines "06-obscured-airfield-input.txt"

let addConnections grid a bs =
    let grid =
        Map.change
            a
            (fun t -> match t with
                      | None -> bs |> Set.ofArray |> Some
                      | Some t -> Set.union t (bs |> Set.ofArray) |> Some)
            grid
    Array.fold
        (fun g b ->
            Map.change
                b
                (fun t -> match t with
                          | None -> a |> Set.singleton |> Some
                          | Some t -> Set.add a t |> Some)
                g)
        grid
        bs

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

// Part 2
let neighborCount (grid : Grid) id =
    grid[id] |> Set.count

let unprocessedNeighborCount (grid : Grid) (coords : Coords) id =
    grid[id] |> Set.filter (fun i -> not <| Map.containsKey i coords) |> Set.count

let processedNeighborCount (grid : Grid) (coords : Coords) id =
    grid[id] |> Set.filter (fun i -> Map.containsKey i coords) |> Set.count

let findCorners  (grid : Grid) =
    Map.keys grid |> Seq.filter (fun id -> neighborCount grid id = 2)

let unprocessedNeighbors (grid : Grid) (coords : Coords) id =
    grid[id] |> Set.filter (fun n -> not <| Map.containsKey n coords)

let processLine (grid : Grid) (coords : Coords) y =
    let rec stepInLine (grid : Grid) (coords : Coords) id x y =
        let coords = Map.add id (x, y) coords
        if y = 0
        then match unprocessedNeighbors grid coords id
                   |> Seq.tryFind (fun i -> unprocessedNeighborCount grid coords i = 2) with
             | Some next -> stepInLine grid coords next (x + 1) y
             | None -> let last = unprocessedNeighbors grid coords id
                                  |> Seq.find (fun i -> unprocessedNeighborCount grid coords i = 1)
                       Map.add last (x + 1, y) coords
        else match unprocessedNeighbors grid coords id
                   |> Seq.tryFind (fun i -> processedNeighborCount grid coords i = 2) with
             | Some next -> stepInLine grid coords next (x + 1) y
             | None -> coords

    if y = 0
    then let c = findCorners grid |> Seq.skip 3 |> Seq.head
         stepInLine grid coords c 0 0
    else let prev = coords |> Seq.find (fun kvp -> kvp.Value = (0, y - 1))
         let next = unprocessedNeighbors grid coords prev.Key |> Seq.head
         stepInLine grid coords next 0 y

let rec processGrid (grid : Grid) (coords : Coords) y =
    let width = Math.Sqrt (Map.count grid) |> Convert.ToInt32
    if y = (width)
    then coords
    else let coords = processLine grid coords y
         processGrid grid coords (y + 1)

let coords = processGrid grid Map.empty<int, Pos> 0

// let sortedCoords = coords
//                    |> Seq.sortBy (fun kvp -> (kvp.Value |> fst), (kvp.Value |> snd))
//                    |> List.ofSeq
//
// for c in sortedCoords do
//     printfn "%d: %d,%d" c.Key (fst c.Value) (snd c.Value)

let p1 = coords[1]
let p2 = coords[2]
let p3 = coords[3]

