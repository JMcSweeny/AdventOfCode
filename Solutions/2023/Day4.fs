namespace Solutions2023

module Day4 =
    open Common

    let private parseLine (line: string) =
        let numbersPart = 
            match indexOfString ": " line with
            | -1 -> line
            | index -> subString (index + 2) line
        split " | " numbersPart
        |> Array.map (fun part -> splitWhitespace part |> Array.map int |> Set.ofArray)
        |> fun parts ->
            match parts with
            | [| winningNumbers; possibleNumbers |] -> winningNumbers, possibleNumbers
            | _ -> failwithf "Expected two parts of %s" numbersPart

    let getMatchingNumbers (winningNumbers: Set<int>, possibleNumbers: Set<int>) =
        Set.intersect winningNumbers possibleNumbers |> Set.count

    let processScratchCards (cards: array<Set<int> * Set<int>>) =
        let initialMap = 
            cards
            |> Array.mapi (fun i _ -> i, 1)
            |> Map.ofArray

        let copyScratchCard (map: Map<int, int>) (index, card) =
            let totalMatchingNumbers = getMatchingNumbers card
            let countOfCurrent = map |> Map.tryFind index |> Option.defaultValue 0
            let cardsToCopy = 
                if totalMatchingNumbers = 0 then Seq.empty
                else seq { index + 1 .. index + totalMatchingNumbers }
            
            cardsToCopy
            |> Seq.fold (fun m i -> 
                m |> Map.change i (fun existing -> 
                    Some ((existing |> Option.defaultValue 0) + 1 * countOfCurrent))) map

        cards
        |> Array.indexed
        |> Array.fold copyScratchCard initialMap

    let scoreMatches count = 
        if count = 0 then 0 else pown 2 (count - 1)

    [<Solution(2023, 4, 1)>]
    let part1 fileName =
        fileName
        |> readLinesAs parseLine
        |> Array.sumBy (getMatchingNumbers >> scoreMatches)

    [<Solution(2023, 4, 2)>]
    let part2 fileName =
        fileName
        |> readLinesAs parseLine
        |> processScratchCards
        |> Map.values
        |> Seq.sum