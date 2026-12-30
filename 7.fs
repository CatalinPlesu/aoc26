[<AutoOpen>]
module Day7

open System.IO
open System.Text.RegularExpressions

let input = File.ReadAllLines "input2.txt"


let parseAt (input: string) =
    let m = Regex.Match(input, @"^(\S+).*? (\d+),(\d+)$")

    if m.Success then
        Some(m.Groups[1].Value, int m.Groups[2].Value, int m.Groups[3].Value)
    else
        None

let parseFrom (input: string) =
    let m = Regex.Match(input, @"^(\S+).*?is.*?([-+]?\d+),([-+]?\d+).*?from (\S+)$")

    if m.Success then
        Some(m.Groups[1].Value, int m.Groups[2].Value, int m.Groups[3].Value, m.Groups[4].Value)
    else
        None


let parseBetween (input: string) =
    let m = Regex.Match(input, @"^(\S+) is between (\S+) and (\S+)$")

    if m.Success then
        Some(m.Groups[1].Value, m.Groups[2].Value, m.Groups[3].Value)
    else
        None

let parseKey (input: string) =
    let m = Regex.Match(input, @"^(\S+)")

    if m.Success then Some(m.Groups[1].Value, input) else None

[<Struct>]
type Point = { X: int; Y: int }


type At = { Pos: Point }

type From = { Target: string; Offset: Point }

type Between = { A: string; B: string }

type Instr =
    | At of At
    | From of From
    | Between of Between

type Location = { Label: string; Instr: Instr }

let parse (line: string) : Location option =
    match parseAt line, parseFrom line, parseBetween line with
    | Some(l, x, y), _, _ ->
        Some
            {
                Label = l
                Instr = At { Pos = { X = x; Y = y } }
            }
    | _, Some(l, dx, dy, t), _ ->
        Some
            {
                Label = l
                Instr =
                    From
                        {
                            Offset = { X = dx; Y = dy }
                            Target = t
                        }
            }
    | _, _, Some(l, a, b) ->
        Some
            {
                Label = l
                Instr = Between { A = a; B = b }
            }
    | _ -> None

let instr = input |> Seq.choose parse

let known =
    instr
    |> Seq.choose (fun loc ->
        match loc.Instr with
        | At a -> Some(loc.Label, a.Pos)
        | _ -> None)
    |> Map.ofSeq

let unknown =
    instr
    |> Seq.filter (fun loc -> not loc.Instr.IsAt)
    |> Seq.map (fun loc -> loc.Label, loc.Instr)
    |> Map.ofSeq

let rec getPosition
    (known: Map<string, Point>)
    (unknown: Map<string, Instr>)
    (target: string)
    : pos: Point * known: Map<string, Point> * unknown: Map<string, Instr> =
    printfn "target=%s known=%A unknown=%A" target (Map.keys known) (Map.keys unknown)

    if known.ContainsKey target then
        known[target], known, unknown
    else
        let instr =
            match unknown.TryFind target with
            | Some i -> i
            | None -> failwithf "missing: '%s'" target

        let label = target
        let unknown = unknown.Remove target

        match instr with
        | From fm ->
            let a, known, unknown = getPosition known unknown fm.Target

            let pos =
                {
                    X = a.X + fm.Offset.X
                    Y = a.Y + fm.Offset.Y
                }

            let known = known.Add(label, pos)
            pos, known, unknown
        | Between bt ->
            let a, known, unknown = getPosition known unknown bt.A
            let b, known, unknown = getPosition known unknown bt.B

            let pos =
                {
                    X = (a.X + b.X) / 2
                    Y = (a.Y + b.Y) / 2
                }

            let known = known.Add(label, pos)
            pos, known, unknown

let a,known,unknown= getPosition known unknown "SHOVEL"
printfn "%d,%d" a.X a.Y

