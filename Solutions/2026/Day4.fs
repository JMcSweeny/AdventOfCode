module Solutions2026.Day4

open Common

let private tryBuildInstruction (barcode: string) (instructionLength: int) : option<list<char>> =
    let n = barcode.Length

    let slots =
        [ 0 .. instructionLength - 1 ]
        |> List.map (fun slot ->
            let forcedColors =
                [ slot .. instructionLength .. n - 1 ]
                |> List.choose (fun idx ->
                    match barcode[idx] with
                    | '?' -> None
                    | c -> Some c)
                |> List.distinct

            match forcedColors with
            | [] -> Some 'r'
            | [ singleColor ] -> Some singleColor
            | _ -> None)

    if slots |> List.forall Option.isSome then
        slots |> List.choose id |> Some
    else
        None

let private shortestInstruction (barcode: string) : list<char> =
    match barcode.Length with
    | 0 -> []
    | n ->
        [ 1 .. n ]
        |> List.pick (fun len -> tryBuildInstruction barcode len)
            

[<Solution(2026, 4, 1)>]
let part1 fileName =
    fileName
    |> readLinesAs shortestInstruction
    |> Array.sumBy List.length

[<Solution(2026, 4, 2)>]
let part2 fileName =
    fileName
    |> readLines
    |> String.concat ""
    |> shortestInstruction
    |> List.length