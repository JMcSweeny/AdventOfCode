module Common

open System
open System.IO
    
let readLines filePath =
    File.ReadAllLines filePath
    
let readText filePath = 
    File.ReadAllText filePath

let readLinesAs fn = readLines >> Array.map fn

let readTextAs fn = readText >> fn

let readGridAs fn = readLines >> Array.mapi (fun y line -> line |> Seq.mapi (fun x c ->  fn x y c)) >> Seq.collect id

type SolutionAttribute(year: int, day: int, part: int) =
    inherit System.Attribute()
    member this.Year = year
    member this.Day = day
    member this.Part = part

let split (seperator: string) (s:string) = s.Split seperator
let splitWhitespace (s: string) = s.Split(Array.empty<char>, StringSplitOptions.RemoveEmptyEntries)
let replace (o: string) (n: string) (s: string) = s.Replace(o, n)
let trim (s: string) = s.Trim()
let contains (substring: string) (s: string) = s.Contains substring
let indexOf (c: char) (s: string) = s.IndexOf c
let indexOfString (str: string) (s: string) = s.IndexOf str
let subString (index: int) (s: string) = s.Substring index 
    
let (|Digit|_|) (c: char) =
    match Char.IsDigit c with
    | true -> Some (int c - int '0')
    | false -> None

