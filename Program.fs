// Learn more about F# at http://fsharp.org

open System
open System.Diagnostics
open System.IO
open System.Reflection
open Common

let parseProgramNumber (input: string) =
    match input.Split('.') with
    | [| y; d; p |] ->
        match Int32.TryParse y, Int32.TryParse d, Int32.TryParse p with
        | (true, year), (true, day), (true, part) -> Ok (year, day, part)
        | _ -> Error (sprintf "Invalid numbers in '%s'. Expected <year>.<day>.<part>" input)
    | _ ->
        Error (sprintf "Invalid format '%s'. Expected <year>.<day>.<part>" input)

let getSolutions() =
    Assembly.GetExecutingAssembly().GetTypes()
    |> Array.collect (fun t -> t.GetMethods())
    |> Array.choose (fun mi -> 
        match mi.GetCustomAttribute(typeof<SolutionAttribute>) with
        | null -> None
        | attr -> Some (attr :?> SolutionAttribute, mi)) 
    |> Array.toList

let runProgram (year, day, part) =
    printfn "Running program %i.%i.%i" year day part

    let tryFindSolution = List.tryFind (fst >> (fun (s: SolutionAttribute) -> s.Year = year && s.Day = day && s.Part = part))
    let inputFilePath = Path.Combine("Input", string year, sprintf "Day%i.txt" day)

    match getSolutions() |> tryFindSolution, File.Exists inputFilePath with
    | Some (_, mi), true ->
        let stopWatch = Stopwatch.StartNew()
        let result = mi.Invoke(null, [|inputFilePath|]) |> string
        stopWatch.Stop()
        Ok (result, stopWatch.ElapsedMilliseconds)
    | Some _, false ->
        Error (sprintf "Input file not found: %s" inputFilePath)
    | None, _ ->
        Error (sprintf "Could not find solution for %i.%i.%i" year day part)

let printProgramResults = function
    | Ok (result, timeElapsed) ->
        printfn "Result: %s" result
        printfn "Program completed in %ims" timeElapsed
        0
    | Error message ->
        eprintfn "Error: %s" message
        1

[<EntryPoint>]
let main argv =
    match Array.tryHead argv with
    | Some arg ->
        arg
        |> parseProgramNumber
        |> Result.bind runProgram
        |> printProgramResults
    | None ->
        eprintfn "Usage: dotnet run <year>.<day>.<part>"
        1