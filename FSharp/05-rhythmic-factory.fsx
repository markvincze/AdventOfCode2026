open System
open System.IO

type Op =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Oct
    | Bksp

let parse (s : string) =
    let s = s[1..(String.length s - 2)]
    if s = "oct" then Oct
    else if s = "bksp" then Bksp
    else if s[0] = '*' then Multiply (s[1..] |> Int32.Parse)
    else if s[0] = '/' then Divide (s[1..] |> Int32.Parse)
    else if s.Contains "->" then let [|a; b|] = s.Split "->" |> Array.map Int32.Parse
                                 Replace (a, b)
    else if String.length s = 1 then Append (Int32.Parse s)
    else failwithf "unexpected input: %s" s

let ops = ((File.ReadAllLines "05-rhythmic-factory-input.txt")[0]).Split " "
          |> Array.map parse

let replace a b n =
    n.ToString()
    |> Seq.map (fun c -> if int c - 48 = a then char (b + 48) else c)
    |> Seq.map (fun c -> c.ToString())
    |> String.concat ""
    |> Int32.Parse

let press op n =
    match op with
    | Append i -> n * 10 + i
    | Multiply i -> n * i
    | Divide i -> n / i
    | Replace (a, b) -> replace a b n
    | Oct -> Convert.ToString(n, 8) |> Int32.Parse
    | Bksp -> n / 10

seq {
    for i in 0..ops.Length - 1 do
        for j in 0..ops.Length - 1 do
            for k in 0..ops.Length - 1 do
                yield i, j, k }
|> Seq.map (fun (i, j, k) -> 0 |> press ops[i] |> press ops[j] |> press ops[k])
|> Seq.distinct
|> Seq.sum

// Part 2
let pressSafe op n =
    match press op n with
    | n2 when n2 <= 9999 -> n2
    | _ -> n

let addIfNotTried ops n q acc =
    let newNums =
        ops
        |> Array.map (fun o -> pressSafe o n)
        |> Array.filter (fun n2 -> not <| Set.contains n2 acc)
        |> Array.distinct
        |> List.ofArray

    (List.append newNums q), (Set.union acc (Set.ofList newNums))

let rec findReachable ops q acc =
    match q with
    | [] -> acc
    | h :: t -> let newQ, newAcc = addIfNotTried ops h t acc
                findReachable ops newQ newAcc

let result2 = findReachable ops [ 0 ] (Set.singleton 0)
              |> Seq.sum
