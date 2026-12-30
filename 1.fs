[<AutoOpen>]
module Day1

open System.IO

let numbers: int list =
    File.ReadAllLines "input.txt" |> Array.toList |> List.map int

// Part 1
let result =
    numbers
    |> List.countBy id
    |> List.sortByDescending (fun (_, count) -> count)
    |> List.take 3
    |> List.map fst
    |> List.reduce (*)

// Part 2
let result2 =
    numbers
    |> List.countBy id
    |> List.sortBy (fun (_, count) -> count)
    |> List.take 3
    |> List.map fst
    |> List.reduce (*)
