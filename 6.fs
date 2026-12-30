[<AutoOpen>]
module Day6

open System.IO

let input =
    File.ReadAllLines "input2.txt"
    |> Seq.map (fun s -> s.Split("-"))
    |> Seq.map (fun arr -> arr.[1].Split(",") |> Seq.map (fun n -> arr.[0], n))
    |> Seq.concat


let allIds = input |> Seq.map (fun (a, b) -> [ a; b ]) |> Seq.concat |> Seq.distinct

let neighborhoods =
    allIds
    |> Seq.map (fun id ->
        let nodes = input |> Seq.filter (fun (a, b) -> id = a || id = b)
        id, nodes)

open System.Collections.Generic

let graphData neighborhoods =
    let edges =
        neighborhoods
        |> Seq.sortBy (fun (_, nodes) -> Seq.length nodes)
        |> Seq.truncate 4

    let neighbors = neighborhoods |> Map.ofSeq

    let inner = edges |> Seq.fold (fun m (k, _) -> Map.remove k m) neighbors

    let queue = Queue<string>(edges |> Seq.map fst)
    let seen = HashSet<string>(edges |> Seq.map fst)

    while queue.Count > 1 do
        let id = queue.Dequeue()
        let pairs = neighbors.[id]

        let collect =
            pairs
            |> Seq.collect (fun (a, b) -> [ a; b ])
            |> Seq.distinct
            |> Seq.filter (fun x -> x <> id)

        collect
        |> Seq.iter (fun n ->
            if seen.Add n then
                queue.Enqueue n)

    queue.Dequeue()

//part 1
graphData neighborhoods |> printfn "%A"
