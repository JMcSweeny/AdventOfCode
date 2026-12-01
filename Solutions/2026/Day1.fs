module Solutions2026.Day1

open Common

let private locate sortFn fileName = 
    fileName
    |> readLinesAs int
    |> Array.countBy id
    |> sortFn snd 
    |> Array.take 3 
    |> Array.map fst 
    |> Array.reduce (*)

[<Solution(2026, 1, 1)>]
let part1 fileName =
    fileName
    |> locate Array.sortByDescending

[<Solution(2026, 1, 2)>]
let part2 fileName =
    fileName
    |> locate Array.sortBy