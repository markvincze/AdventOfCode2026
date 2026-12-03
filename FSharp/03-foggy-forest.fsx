open System
open System.IO

let inputLines = File.ReadAllLines "03-foggy-forest-input.txt"
let grid = Array2D.init 
               (inputLines[0].Length)
               (Array.length  inputLines)
               (fun x y -> inputLines[y][x] = '#')

let isSquare (grid : bool[,]) (x, y) s =
    grid[x, y] && grid[x + s - 1, y] && grid[x, y + s - 1] && grid[x + s - 1, y + s - 1]

let squares (grid : bool[,]) (x, y) =
    let maxSize = min (Array2D.length1 grid - x) (Array2D.length2 grid - y)
    printfn "Checking squares at (%d, %d) with max size %d" x y maxSize
    [2 .. maxSize]
    |> Seq.filter (fun s -> isSquare grid (x, y) s)
    |> Seq.length

let width = Array2D.length1 grid
let height = Array2D.length2 grid

seq {
    for x in 0..width-1 do
        for y in 0..height-1 do
            yield x,y }
|> Seq.map (fun (x, y) -> squares grid (x, y))
|> Seq.sum

