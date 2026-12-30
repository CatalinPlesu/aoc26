[<AutoOpen>]
module Day2

let waypoint = "roygbv"

// Part 1
let moveNext (index, distance) char =
    let indexOfTarget = waypoint.IndexOf(char: char)

    let travelNow =
        if indexOfTarget > index then
            indexOfTarget - index
        else
            6 - index + indexOfTarget

    (indexOfTarget, distance + travelNow)

let travelCost (prog: string) : int =
    prog.ToCharArray() |> Array.fold moveNext (0, 0) |> snd


// Part 2

let farthest (index: int, program: string, symbols: (char * int) array) x =
    let symbols2 =
        symbols
        |> Array.filter (fun (_, available) -> available > 0)
        |> Array.map (fun (char, available) -> (char, available, moveNext (index, 0) char |> snd))
        |> Array.maxBy (fun (_, _, distance) -> distance)

    printfn "%A" symbols2
    let (ch, count, _) = symbols2
    let idx = symbols |> Array.findIndex (fun (c, _) -> c = ch)
    let (_, prevCount) = symbols[idx]
    let reducedSymbols = symbols |> Array.updateAt idx (ch, prevCount - 1)
    (waypoint.IndexOf(ch), program + string ch, reducedSymbols)

let rewriteProgram (prog: string) =
    let symbols = prog.ToCharArray() |> Array.countBy id
    Array.fold farthest (0, "", symbols) (prog.ToCharArray())
