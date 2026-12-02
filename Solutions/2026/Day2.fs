module Solutions2026.Day2

open System
open Common

let private stringOfChars (chars: seq<char>) =
    chars |> Seq.toArray |> String

let private computeDistance (program: seq<char>) =
    let initialWaypoints = "roygbv"

    let travel (waypoints: string, totalDistance: int) (nextWaypoint: char) =
        let extendedWaypoints = waypoints + initialWaypoints

        let distanceTraveled = 
            extendedWaypoints
            |> Seq.indexed
            |> Seq.findIndex (fun (i,w) -> i > 0 && w = nextWaypoint)

        let nextWaypoints = 
            extendedWaypoints 
            |> Seq.skip distanceTraveled 
            |> stringOfChars

        nextWaypoints, totalDistance + distanceTraveled

    program
    |> Seq.fold travel (initialWaypoints, 0)
    |> snd

let private rearrange (program: string) =
    let optimalOrder = "rvbgyo"

    let order (arranged: string, remaining: string) (waypoint: char) =
        let nextArranged = remaining |> String.filter ((=) waypoint) |> stringOfChars
        let nextRemaining = remaining |> String.filter ((<>) waypoint) |> stringOfChars
        arranged + nextArranged, nextRemaining

    optimalOrder
    |> Seq.fold order ("", program)
    |> fst

[<Solution(2026, 2, 1)>]
let part1 fileName =
    fileName
    |> readText
    |> computeDistance

[<Solution(2026, 2, 2)>]
let part2 fileName =
    fileName
    |> readText
    |> rearrange
    |> computeDistance