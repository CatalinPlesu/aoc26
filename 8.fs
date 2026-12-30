let seed = 
// part 1
let start = 
let length = 

let mutable passwordString = seed
let mutable n = 1

let requiredLength = start + length

while passwordString.Length < requiredLength do
    let substring = passwordString.Substring(n - 1, n)
    printfn "%A" substring
    let reversed = substring.ToCharArray() |> Array.rev |> System.String
    passwordString <- passwordString + reversed
    n <- n + 1

passwordString.Substring(start - 1, length)
