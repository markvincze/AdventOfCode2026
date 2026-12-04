open System.IO

let input = File.ReadAllLines "04-perilous-pier-input.txt"

let isSolution (spec : string) (inst : string) =
    spec
    |> Seq.indexed 
    |> Seq.forall
           (fun (i, c) -> c = '?' || c = inst[i % (String.length inst)])

let rec minLength (spec : string) prefix =
    let cur = spec[(String.length prefix)]
    let candidates = 
        if cur = '?'
        then ['r'; 'o'; 'y'; 'g'; 'b'; 'v']
        else [cur]

    candidates
    |> List.map (fun c ->
           let prefix = prefix + (string c)
           if isSolution spec prefix
           then String.length prefix
           else minLength spec prefix)
    |> List.min

let result1 = input
              |> Array.map (fun s -> minLength s "")
              |> Array.sum

