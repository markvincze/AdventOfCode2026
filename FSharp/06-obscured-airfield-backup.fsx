open System
open System.IO

type Pos = int * int
type Coords = Map<int, Pos>
type Grid = Map<int, Set<int>>
type Dir = Up | Down | Right | Left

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
let corners (grid : Grid) (coords : Coords) =
    grid
    |> Seq.filter (fun kvp -> kvp.Value |> Set.filter (fun id -> not <| Map.containsKey id coords) |> Set.count = 2)
    |> Seq.map (fun kvp -> kvp.Key)

let findNextCorner (grid : Grid) (coords : Coords) (lastCorner : int option) =
    let cs = corners grid coords
    match lastCorner with
    | None -> cs |> Seq.head
    | Some id -> cs
                 |> Seq.filter (fun c -> Set.intersect (grid[id]) (grid[c])
                                         |> Set.count = 2)
                 |> Seq.head

let neighborCount (grid : Grid) id =
    grid[id] |> Set.count

let unprocessedNeighborCount (grid : Grid) (coords : Coords) id =
    grid[id] |> Set.filter (fun i -> not <| Map.containsKey i coords) |> Set.count

let neighborsWithLines (grid : Grid) (coords : Coords) id n =
    grid[id] |> Set.filter (fun id -> not <| Map.containsKey id coords &&
                                       unprocessedNeighborCount grid coords id = n)

let step dir (x, y) =
    match dir with
    | Up -> (x, y - 1)
    | Right -> (x + 1, y - 1)
    | Down -> (x, y + 1)
    | Left -> (x - 1, y)

// let rec processBorder (grid : Grid) (coords : Coords) dir cur =
//     let next = neighborsWithLines grid coords cur 2
//     if Set.isEmpty next
//     then let nextCorner = neighborsWithLines grid coords cur 1
//          match Seq.tryHead nextCorner with
//          | Some nextCorner -> Map.add nextCorner (step dir coords[cur]) coords, Some nextCorner
//          | None -> coords, None
//     else let next = Seq.head next
//          processBorder grid (Map.add next (step dir coords[cur]) coords) dir next
//
// let rec assignCoords (grid : Grid) (coords : Coords) (lastCorner : int option) =
//     let c = findNextCorner grid coords lastCorner
//     let coords, nc = processBorder grid coords Right c
//     let coords, nc = processBorder grid coords Down (Option.get nc)
//     let coords, nc = processBorder grid coords Left (Option.get nc)
//     let coords, nc = processBorder grid coords Up (Option.get nc)
//     assignCoords grid coords (Some c)

// let findFirstBorder (grid : Grid) =
//     let corner 
//     let corners = grid
//                   |> Seq.filter (fun kvp -> Set.count kvp.Value =  2)
//                   |> Seq.map (fun kvp -> kvp.Key)
//     let borders = grid
//                   |> Seq.filter (fun kvp -> Set.count kvp.Value =  3)
//                   |> Seq.map (fun kvp -> kvp.Key)

let findCorners  (grid : Grid) =
    Map.keys grid |> Seq.filter (fun id -> neighborCount grid id = 2)

let findNewCorners  (grid : Grid) (coords : Coords) =
    Map.keys grid |> Seq.filter (fun id -> unprocessedNeighborCount grid coords id = 2)

let findNewBorders (grid : Grid) (coords : Coords) =
    Map.keys grid |> Seq.filter (fun id -> unprocessedNeighborCount grid coords id = 2)

let unprocessedNeighbors (grid : Grid) (coords : Coords) id =
    grid[id] |> Set.filter (fun n -> not <| Map.containsKey n coords)

let rec processBorder (grid : Grid) (coords : Coords) cur pos dir =
    let coords = (Map.add cur pos coords)
    match unprocessedNeighbors grid coords cur |> Seq.tryHead with
    | Some next -> processBorder grid coords next (step dir pos) dir
    | None -> cur, pos, coords

let firstUnprocessedNeighbor (grid : Grid) (coords : Coords) outOf id =
    outOf
    |> Seq.filter (fun o -> grid[id] |> Set.contains o)
    |> Seq.filter (fun o -> Map.containsKey o coords |> not)
    |> Seq.head

// let processFirstLayer (grid : Grid) (coords : Coords) =
//     let newCorners = findNewCorners grid coords
//     let newBorders = findNewBorders grid coords
//     let corner = newCorners |> Seq.head
//     let next = firstUnprocessedNeighbor grid coords newBorders corner
//     let last, pos, coords = processBorder grid coords next (1, 0) Right
//     let corner = firstUnprocessedNeighbor grid coords newCorners last
//     let next = firstUnprocessedNeighbor grid coords newBorders corner
//     let last, pos, coords = processBorder grid coords next (step Right pos) Down

// grid |> Map.count 

let processLine (grid : Grid) (coords : Coords) y =
    // printfn "process line %d" y
    let rec stepInLine (grid : Grid) (coords : Coords) id x y =
        // printfn "Processing stepInLine at %d, %d, with %d" x y id
        let coords = Map.add id (x, y) coords
        match unprocessedNeighbors grid coords id
              |> Seq.tryFind (fun i -> unprocessedNeighborCount grid coords i = 2) with
        | Some next -> stepInLine grid coords next (x + 1) y
        | None -> //printfn "Did not find next in line, x: %d, y: %d" x y
                  let last = unprocessedNeighbors grid coords id
                             |> Seq.find (fun i -> unprocessedNeighborCount grid coords i = 1)
                  Map.add last (x + 1, y) coords

    if y = 0
    then let c = findCorners grid |> Seq.skip 0 |> Seq.head
         stepInLine grid coords c 0 0
    else let prev = coords |> Seq.find (fun kvp -> kvp.Value = (0, y - 1))
         let next = unprocessedNeighbors grid coords prev.Key |> Seq.head
         stepInLine grid coords next 0 y

let rec processGrid (grid : Grid) (coords : Coords) y =
    let width = Math.Sqrt (Map.count grid) |> Convert.ToInt32
    // printfn "WIDTH: %d" width
    if y = (width - 2)
    then coords
    else let coords = processLine grid coords y
         processGrid grid coords (y + 1)

let coords = processGrid grid Map.empty<int, Pos> 0

let sortedCoords = coords
                   |> Seq.sortBy (fun kvp -> (kvp.Value |> fst), (kvp.Value |> snd))
                   |> List.ofSeq

for c in sortedCoords do
    printfn "%d: %d,%d" c.Key (fst c.Value) (snd c.Value)

let p1 = coords[1]
// let p2 = coords[2]
let p3 = coords[3]
//
// for y in 0..39 do
//     for x in 0..40 do
//         let id = coords |> Seq.find (fun kvp -> kvp.Value = (x, y))
//         printf "%d," id.Key
//     printfn ""

// let processLayer (grid : Grid) (coords : Coords) (layer : int) =
//     let newCorners = findNewCorners  grid coords
//     let newBorders = findNewBorders  grid coords
//     let c = newCorners |> Seq.head
//     let n = newBorders |> Seq.filter (fun id -> grid[c] |> Set.contains id) |> Seq.head
//
//
//











// 7-8
// 6-9,8
// 1-4,6
// 5-7,6,2
// 9-2,4
// 3-1
// 8-3

//
//
// 2 - 5 - 7
// |   |   |
// 9 - 6 - 1

  // [[2, (0, 0)]; [9, (0, 1)]; [5, (1, 0)]; [6, (1, 1)]; [7, (2, 0)];
  //  [1, (2, 1)]; [3, (3, 1)]]
//
//     [(1, (2, 1)); (2, (0, 0)); (3, (3, 1)); (5, (1, 0)); (6, (1, 1));
//      (7, (2, 0)); (9, (0, 1))]




