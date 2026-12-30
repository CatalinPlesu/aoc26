[<AutoOpen>]
module Day4

open System.IO

let barcodes = File.ReadAllLines "barcodes.txt"

let doesItMatch (badBarcode: string) (newInstruction: string) =
    let repeatedInstruction =
        seq {
            while true do
                yield! newInstruction
        }

    Seq.zip badBarcode repeatedInstruction

    |> Seq.forall (fun (left, right) -> left = '?' || left = right)

let plausiblePositions (barcode: string) (char: char) =
    barcode
    |> Seq.indexed
    |> Seq.choose (fun (i, x) -> if x = char then Some i else None)


let vocab barcode =
    barcode |> Seq.filter System.Char.IsLetter |> Seq.distinct

let collapseSolutions barcode =
    let vocab = vocab barcode
    let min = Seq.length vocab
    let max = String.length barcode

    let charPositions =
        vocab
        |> Seq.map (fun c ->
            let pl = c, plausiblePositions barcode c
            pl)

    let slotSequence =
        seq { min..max }
        |> Seq.map (fun slots ->
            let charSlotPosition =
                charPositions
                |> Seq.map (fun (c, idxs) -> c, idxs |> Seq.map (fun idx -> idx % slots))

            slots, charSlotPosition)

    slotSequence
    |> Seq.map (fun (slots, positions) ->
        slots, positions |> Seq.map (fun (char, indexes) -> char, Seq.distinct indexes))
    |> Seq.tryPick (fun (slots, positions) ->
        //        if positions |> Seq.map snd |> Seq.concat |> Seq.distinct |> Seq.length < Seq.length vocab then
        let all = positions |> Seq.collect snd |> Seq.toList

        if List.length all <> (all |> List.distinct |> List.length) then
            None
        else
            let solution = Operators.max 1 slots
            Some(solution, positions))
    |> Option.defaultValue (1, Seq.empty)


// part 1
barcodes
|> Array.map collapseSolutions
|> Array.sumBy (fun (instructions, _) -> instructions)

// part 2
barcodes |> String.concat "" |> collapseSolutions
