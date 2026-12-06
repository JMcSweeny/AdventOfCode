module Solutions2026.Day6

open Common

let private add (x1, y1) (x2, y2) = x1 + x2, y1 + y2
let private subtract (x1, y1) (x2, y2) = x1 - x2, y1 - y2
let private isAdjacent (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2) = 1

let assignCoordinates
    (adjacencyMap: Map<string, string list>)
    (start: string)
    (direction1: int * int)
    (direction2: int * int)
    : Map<string, int * int> =

    // Places every not-yet-placed neighbour of `node`
    let place (positions: Map<string, int * int>) (node: string) =
        let current = positions[node]

        let occupiedDirections =
            adjacencyMap[node]
            |> List.choose (fun neighbor ->
                positions
                |> Map.tryFind neighbor
                |> Option.map (fun point -> subtract point current))

        let availableDirections =
            [ direction1; direction2 ]
            |> List.filter (fun d -> not (List.contains d occupiedDirections))

        let unvisited =
            adjacencyMap[node]
            |> List.filter (fun neighbor -> not (Map.containsKey neighbor positions))

        let placedAround neighbor =
            adjacencyMap[neighbor]
            |> List.filter ((<>) node)
            |> List.choose (fun other -> Map.tryFind other positions)

        let fits neighbor direction =
            placedAround neighbor
            |> List.forall (isAdjacent (add current direction))

        unvisited
        |> List.sortByDescending (placedAround >> List.length)
        |> List.fold
            (fun (acc, remaining) neighbor ->
                match remaining |> List.tryFind (fits neighbor) with
                | Some direction ->
                    Map.add neighbor (add current direction) acc,
                    List.filter ((<>) direction) remaining
                | None -> acc, remaining)
            (positions, availableDirections)
        |> fst

    let rec visitLayer (frontier: string list) (positions: Map<string, int * int>) =
        match frontier with
        | [] -> positions
        | _ ->
            let nextFrontier =
                frontier
                |> List.collect (fun node -> adjacencyMap[node])
                |> List.filter (fun n -> not (Map.containsKey n positions))
                |> List.distinct

            let placed = frontier |> List.fold place positions
            visitLayer nextFrontier placed

    visitLayer [ start ] (Map.ofList [ (start, (0, 0)) ])


let private solve (adjacencyMap: Map<string, string list>) =
    let corner = adjacencyMap |> Map.findKey (fun _ neighbors -> neighbors.Length = 2)
    let anchors = [ "1", (47, 30); "2", (29, 59); "3", (56, 35) ]
    let anchorId, (targetX, targetY) = List.head anchors

    let orientations =
        [
            ( ( 1,  0), ( 0,  1) )
            ( ( 0,  1), (-1,  0) )
            ( (-1,  0), ( 0, -1) )
            ( ( 0, -1), ( 1,  0) )
            ( ( 1,  0), ( 0, -1) )
            ( ( 0, -1), (-1,  0) )
            ( (-1,  0), ( 0,  1) )
            ( ( 0,  1), ( 1,  0) )
        ]

    orientations
    |> List.pick (fun (d1, d2) ->
        let grid = assignCoordinates adjacencyMap corner d1 d2
        let offset = subtract (targetX, targetY) grid[anchorId]
        let place id = add offset grid[id]

        if anchors |> List.forall (fun (id, point) -> place id = point) then
            let x, y = place "2026"
            Some (x,y)
        else
            None)

let findDistancesFromNode (adjacencyMap: Map<string, list<string>>) (start: string) : Map<string, int> =
    let rec traverse (frontier: list<string>) (distance: int) (visited: Map<string, int>) =
        match frontier with
        | [] -> visited
        | _ ->
            let nextDistance = distance + 1
 
            let nextFrontier =
                frontier
                |> List.collect (fun node ->
                    adjacencyMap
                    |> Map.tryFind node
                    |> Option.defaultValue [])
                |> List.filter (fun neighbor -> not (Map.containsKey neighbor visited))
                |> List.distinct

            let updatedVisited =
                nextFrontier
                |> List.fold (fun acc node -> Map.add node nextDistance acc) visited

            traverse nextFrontier nextDistance updatedVisited

    traverse [ start ] 0 (Map.ofList [ (start, 0) ])

let private edges (line: string) =
    let parts = split "-" line
    let lightId = parts.[0]
    let connectingLightIds = split "," parts.[1]
    connectingLightIds
    |> Array.collect (fun cid -> [| lightId, cid; cid, lightId |])

let private buildAdjacencyMap (edges: array<string * string>) = 
    edges
    |> Array.fold (fun adjacencyMap (k, v) -> 
        let existing = adjacencyMap |> Map.tryFind k |> Option.defaultValue []
        Map.add k (v :: existing) adjacencyMap
    ) Map.empty

let findCenterLight (adjacencyMap: Map<string, list<string>>) =
    let gridSize = adjacencyMap.Count |> float |> sqrt |> int
    let distanceToCenter = gridSize - 1
    let corners = adjacencyMap |> Map.filter (fun _ v -> v.Length = 2) |> Map.keys |> Seq.toList
    let distancesFromEachCorner = corners |> List.map (findDistancesFromNode adjacencyMap)
    let hasDistanceToCenter = distancesFromEachCorner |> List.collect (fun distanceMap -> 
        distanceMap |> Map.filter (fun _ v -> v = distanceToCenter) |> Map.keys |> Seq.toList
    )
    hasDistanceToCenter
    |> List.countBy id
    |> List.find (fun (_, count) -> count = 4)
    |> fst


[<Solution(2026, 6, 1)>]
let part1 fileName =
    fileName
    |> readLinesAs edges
    |> Array.collect id
    |> buildAdjacencyMap
    |> findCenterLight

[<Solution(2026, 6, 2)>]
let part2 fileName =
    fileName
    |> readLinesAs edges
    |> Array.collect id
    |> buildAdjacencyMap
    |> solve