namespace Solutions2023

module Day3 =
    open Common

    type Symbol = { X: int; Y: int; Value: char; }
    type Number = 
        { StartX: int; EndX: int; Y: int; Value: int; }
        member this.IsAdjacentTo(s: Symbol) =
            s.X >= this.StartX - 1 && s.X <= this.EndX + 1 &&
            s.Y >= this.Y - 1 && s.Y <= this.Y + 1
    type State = { Numbers: list<Number>; Symbols: list<Symbol>; Current: option<Number>; }

    let private flushCurrent (state: State) =
        match state.Current with
        | None -> state
        | Some currentNumber -> { state with Numbers = currentNumber :: state.Numbers; Current = None; } 

    let private foldLine (state: State) ((x, y, c)) =
        match c with
        | Digit d -> 
            let nextCurrent =
                match state.Current with
                | Some currentNumber -> Some { currentNumber with EndX = x; Value = int (string currentNumber.Value + string d); }
                | None -> Some { StartX = x; EndX = x; Y = y; Value = d; }
            { state with Current = nextCurrent }
        | '.' -> flushCurrent state
        | _ -> { flushCurrent state with Symbols = { X = x; Y = y; Value = c; } :: state.Symbols }

    let private findPartNumbers (numbers: array<Number>, symbols: array<Symbol>) =
        numbers
        |> Array.filter (fun n -> symbols |> Array.exists n.IsAdjacentTo)

    let private findGearRatios (numbers: array<Number>, symbols: array<Symbol>) =
        let gears = symbols |> Array.filter (fun s -> s.Value = '*')
        let getAdjacentGears (number: Number) =
            gears
            |> Array.filter number.IsAdjacentTo
            |> Array.map (fun g -> g, number)

        numbers
        |> Array.collect getAdjacentGears
        |> Array.groupBy fst
        |> Array.choose (fun (_, pairs) -> 
            match pairs with
            | [| _, n1; _, n2; |] -> Some (n1.Value * n2.Value)
            | _ -> None)

    let private parseLine (y: int) (line: string) =
        line
        |> Seq.mapi (fun x c -> x,y,c)
        |> Seq.fold foldLine { Numbers = list.Empty; Symbols = list.Empty; Current = None; }
        |> flushCurrent
        |> fun state -> state.Numbers, state.Symbols

    let private parseGrid = readLines >> Array.mapi parseLine >> fun p -> p |> Array.collect (fst >> List.toArray), p |> Array.collect (snd >> List.toArray)
        
    [<Solution(2023, 3, 1)>]
    let part1 fileName =
        fileName
        |> parseGrid
        |> findPartNumbers
        |> Array.sumBy (fun numbers -> numbers.Value)

    [<Solution(2023, 3, 2)>]
    let part2 fileName =
        fileName
        |> parseGrid
        |> findGearRatios
        |> Array.sum
