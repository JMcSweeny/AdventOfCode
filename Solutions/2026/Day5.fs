module Solutions2026.Day5

open System
open Common
open System.Text.RegularExpressions

type Button = string -> string

let private pressButtons (maxSteps: int) (start: string) (buttons: list<Button>) : Set<string> =
    let rec press (step: int) (visited: Set<string>) (frontier: list<string>) =
        if step >= maxSteps then
            visited
        else
            match frontier with
            | [] -> visited
            | _ ->
                let nextStates =
                    frontier
                    |> List.collect (fun state ->
                        buttons |> List.map (fun btn -> btn state))
                    |> List.filter (fun s -> not (visited.Contains s))
                    |> List.distinct

                let updatedVisited =
                    nextStates |> List.fold (fun (acc: Set<string>) s -> acc.Add s) visited

                press (step + 1) updatedVisited nextStates

    press 0 (Set.ofList [ start ]) [ start ]

let private append (appendWith: string) (value: string) =
    match value with
    | "0" -> appendWith
    | v -> v + appendWith

let private multiply (multiplyWith: string) (value: string) =
    int value * int multiplyWith |> string

let private divide (divideWith: string) (value: string) =
    int value / int divideWith |> string

let private replaceDigit (oldValue: string) (newValue: string) (value: string) =
    replace oldValue newValue value

let private octal (value: string) =
    Convert.ToString(int value, 8)

let private backspace (value: string) =
    match value.Length with
    | l when l <= 1 -> "0"
    | l -> value[..l-2]

let private fourDigitGuard (button: Button): Button =
    fun (value: string) ->
        let next = button value
        if next.Length <= 4 then next else value

let private parseButtons (text: string): list<Button> =
    let matches = Regex.Matches(text, @"\[([^\[\]]+)\]")
    [ for m in matches -> m.Groups[1].Value ]
    |> List.map (fun buttonString -> 
        match buttonString with
        | b when b.Length = 1 -> append b
        | b when b[0] = '*' -> multiply b[1..]
        | b when b[0] = '/' -> divide b[1..]
        | b when contains "->" b -> replaceDigit b[0..0] b[3..3]
        | "oct" -> octal
        | "bksp" -> backspace
        | _ -> id
    )

[<Solution(2026, 5, 1)>]
let part1 fileName =
    fileName
    |> readTextAs parseButtons
    |> pressButtons 3 "0"
    |> Set.toArray
    |> Array.sumBy int

[<Solution(2026, 5, 2)>]
let part2 fileName =
    fileName
    |> readTextAs parseButtons
    |> List.map fourDigitGuard
    |> pressButtons 999 "0"
    |> Set.toArray
    |> Array.sumBy int