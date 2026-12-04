module Solutions2026.Day3

open Common

let countSquares (allowRotated: bool) (coords: array<(int * int) * char>) =
    let trees =
        coords
        |> Array.choose (fun (pos, c) -> if c = '#' then Some pos else None)
        |> Set.ofArray

    let treeList = Set.toArray trees

    let isAxisAligned dx dy =
        dx > 0 && dy = 0 || dx = 0 && dy > 0

    Array.allPairs treeList treeList
    |> Array.choose (fun ((x1, y1), (x2, y2)) ->
        let dx = x2 - x1
        let dy = y2 - y1

        match allowRotated, (x1, y1) = (x2, y2), isAxisAligned dx dy with
        | _, true, _ -> None
        | false, _, false -> None
        | _ ->
            let p3 = x1 - dy, y1 + dx
            let p4 = x2 - dy, y2 + dx

            if trees.Contains p3 && trees.Contains p4 then
                Some(set [ x1, y1; x2, y2; p3; p4 ])
            else
                None)
    |> Set.ofArray
    |> Set.count

[<Solution(2026, 3, 1)>]
let part1 fileName =
    fileName
    |> readGridAs (fun x y c -> (x, y), c)
    |> Seq.toArray
    |> countSquares false

[<Solution(2026, 3, 2)>]
let part2 fileName =
    fileName
    |> readGridAs (fun x y c -> (x, y), c)
    |> Seq.toArray
    |> countSquares true