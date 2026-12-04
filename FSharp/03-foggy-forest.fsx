open System.IO

let inputLines = File.ReadAllLines "03-foggy-forest-input.txt"

let grid = Array2D.init 
               (inputLines[0].Length)
               (Array.length  inputLines)
               (fun x y -> inputLines[y][x] = '#')

let areAllTrees (grid : bool[,]) ps =
    let width = Array2D.length1 grid
    let height = Array2D.length2 grid
    ps
    |> List.forall
           (fun (x, y) -> x >= 0 && x < width && y >= 0 && y < height && grid[x,y])

let isSquareRotated (grid : bool[,]) (x, y) s r =
    if r > (1 + (s - 2) * 2)
    then failwith "Too high rotation"

    if r <= s - 1
    then areAllTrees
             grid
             [ (x, y); (x + s - 1, y + r); (x - r, y + s - 1); (x + s - 1 - r, y + s - 1 + r) ]
    else let r1 = (s - 1)
         let r2 = r - (s - 1)
         areAllTrees
             grid
             [ (x, y); (x + s - 1 - r2, y + r1); (x - r1, y + s - 1 - r2); (x + s - 1 - r1 - r2, y + s - 1 + r1 - r2) ]

let squares (grid : bool[,]) (x, y) =
    let maxSize = min (Array2D.length1 grid - x) (Array2D.length2 grid - y)
    // printfn "Checking squares at (%d, %d) with max size %d" x y maxSize
    [2 .. maxSize]
    |> Seq.filter (fun s -> isSquareRotated grid (x, y) s 0)
    |> Seq.length

let width = Array2D.length1 grid
let height = Array2D.length2 grid

let result1 =
    seq {
        for x in 0..width-1 do
            for y in 0..height-1 do
                yield x,y }
    |> Seq.map (fun (x, y) -> squares grid (x, y))
    |> Seq.sum

// Part 2

let squaresRotated (grid : bool[,]) (x, y) =
    let maxSize = max (Array2D.length1 grid - x) (Array2D.length2 grid - y)
    seq {
        for s in 2..(maxSize) do
            for r in 0..(1 + (s - 2) * 2) do
                yield s,r }
    |> Seq.filter (fun (s, r) -> isSquareRotated grid (x, y) s r)
    |> Seq.length

let result2 =
    seq {
        for x in 0..width-1 do
            for y in 0..height-1 do
                yield x,y }
    |> Seq.map (fun (x, y) -> squaresRotated grid (x, y))
    |> Seq.sum

