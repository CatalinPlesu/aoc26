[<AutoOpen>]
module Day3

open System.IO

let forest =
    File.ReadAllLines("forest.txt")
    |> Array.map (fun line -> line.TrimEnd())
    |> Array.filter (fun line -> line.Length > 0)
    |> array2D

let checkSquare (x, y) (forest: char array2d) =
    let bottomLeftOnesXs =
        forest[*, y]
        |> Array.indexed
        |> Array.filter (fun (idx, ch) -> ch = '#' && idx > x)
        |> Array.map fst

    let squareSizes =
        bottomLeftOnesXs
        |> Array.filter (fun xx ->
            let delta = xx - x

            try
                forest[xx, y + delta] = '#' && forest[x, y + delta] = '#'
            with :? System.IndexOutOfRangeException ->
                false)
        |> Array.map (fun xx -> xx - x)

    squareSizes



let countSquares (forest: char array2d) =
    let mutable total = 0

    for x in 0 .. Array2D.length1 forest - 1 do
        for y in 0 .. Array2D.length2 forest - 1 do
            if forest[x, y] = '#' then
                total <- total + (checkSquare (x, y) forest).Length

    total

// Part 2


let countRotatedSquares (forest: char array2d) =
    let mutable total = 0

    for x in 0 .. Array2D.length1 forest - 1 do
        for y in 0 .. Array2D.length2 forest - 1 do
            for size in 1 .. Array2D.length1 forest - 1 do
                for play in 1..size do
                    try
                        let other = size - play

                        if
                            forest[x, y] = '#'
                            && forest[x - play, y + other] = '#'
                            && forest[x + other - play, y + other + play] = '#'
                            && forest[x + other, y + play] = '#'
                        then
                            total <- total + 1
                    with :? System.IndexOutOfRangeException ->
                        ()


    total
