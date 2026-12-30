//[<AutoOpen>]
//module Day5

let input = "[1->9] [*7] [oct] [0->9] [3] [bksp] [*9] [/2] [6]"

let buttons = input.Split(" ")

let appendButton (digits: string) value =
    if value = 0 then
        int digits
    else
        int (string value + digits)

let multiplyButton number value = number * value

let divideButton number value = value / number

let replaceButton (a: string) (b: string) value =
    value
    |> string
    |> fun s -> s.Replace(a, b)
    |> int

let octButton (value: int) =
    System.Convert.ToString(value, 8) |> int

let bkspButton value = value / 10

let matchButton (button: string) =
    printfn "%A" button

    match button.Substring(1, button.Length - 2) with
    | "bksp" -> bkspButton
    | "oct" -> octButton
    | s when s.Contains "->" ->
        let s = s.Split "->"
        replaceButton s.[0] s.[1]
    | s when s.Contains "*" ->
        let s = s.Replace("*", "")
        multiplyButton (int s)
    | s when s.Contains "/" ->
        let s = s.Replace("/", "")
        divideButton (int s)
    | other -> appendButton other

let dontPressButton value = value

let buttonOps = [ dontPressButton; yield! buttons |> Seq.map matchButton ]

let triples xs ys zs =
    [
        for x in xs do
            for y in ys do
                for z in zs do
                    yield x, y, z
    ]

triples buttonOps buttonOps buttonOps
|> List.map (fun (a, b, c) -> 0 |> a |> b |> c)
|> List.distinct
|> List.sum

// part 2
let limit op v =
    let r = op v
    if r > 9999 then v else r

open System.Collections.Generic

let bfs buttons =
    seq {
        let seen = HashSet<int>([ 0 ])
        let queue = Queue<int * (int -> int) list>()
        queue.Enqueue((0, [ dontPressButton ]))
        yield 0

        while queue.Count > 0 do
            let (value, chain) = queue.Dequeue()
            let next = Queue<int -> int>(buttonOps)

            while next.Count > 0 do
                let btn = next.Dequeue()
                let newValue = btn value

                if newValue <= 9999 && seen.Add newValue then
                    yield newValue
                    queue.Enqueue((newValue, chain @ [ btn ]))
    }
buttonOps
|> bfs
|> Seq.distinct 
|> Seq.sum
