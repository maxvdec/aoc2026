import Data.List (foldl')
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

type Coord = (Int, Int)
type RoomIdentifier = Char
type Distance = Int

data RoomTile = Space | Wall
    deriving (Show, Eq)

type MundaneMap = [[RoomTile]]
type RecursiveMap = [[RoomIdentifier]]

data Room = Room
    { iden :: RoomIdentifier
    , mundane :: MundaneMap
    , recursive :: RecursiveMap
    }
    deriving (Show, Eq)

type RoomTable = Map RoomIdentifier Room

type Graph = Map Coord (Map Coord Distance)

data Summary = Summary
    { size :: Int
    , connections :: Graph
    }
    deriving (Show, Eq)

type SummaryTable = Map RoomIdentifier Summary

parseFile :: String -> RoomTable
parseFile contents =
    Map.fromList
        [ (iden room, room)
        | block <- splitOn "Room " contents
        , not (null (words block))
        , let room = parseRoom block
        ]

parseRoom :: String -> Room
parseRoom block =
    let ls = lines $ filter (/= '\r') block
        identifier = head $ tail $ head ls

        grids =
            filter (not . null) (tail ls)

        n = length (head grids)

        recur = take n grids
        mund = drop n grids
     in Room
            { iden = identifier
            , recursive = recur
            , mundane = map (map charToTile) mund
            }

charToTile :: Char -> RoomTile
charToTile '#' = Wall
charToTile '.' = Space
charToTile _ = error "Invalid tile"

emptyGraph :: Graph
emptyGraph = Map.empty

addDirectedEdge ::
    Coord -> Coord -> Distance -> Graph -> Graph
addDirectedEdge a b distance =
    Map.insertWith
        (Map.unionWith min)
        a
        (Map.singleton b distance)

addEdge ::
    Coord -> Coord -> Distance -> Graph -> Graph
addEdge a b distance graph =
    addDirectedEdge b a distance $
        addDirectedEdge a b distance graph

neighbours :: Coord -> [Coord]
neighbours (x, y) =
    [ (x + 1, y)
    , (x - 1, y)
    , (x, y + 1)
    , (x, y - 1)
    ]

isBoundary :: Int -> Coord -> Bool
isBoundary n (x, y) =
    x == 0
        || y == 0
        || x == n - 1
        || y == n - 1

graphEdges :: Graph -> [(Coord, Coord, Distance)]
graphEdges graph =
    [ (a, b, distance)
    | (a, edges) <- Map.toList graph
    , (b, distance) <- Map.toList edges
    ]

dijkstra :: Graph -> Coord -> Map Coord Distance
dijkstra graph start =
    go
        (Set.singleton (0, start))
        (Map.singleton start 0)
  where
    go queue distances =
        case Set.minView queue of
            Nothing -> distances
            Just ((distance, node), remaining)
                | distance > distances Map.! node ->
                    go remaining distances
                | otherwise ->
                    let adjacent =
                            Map.toList $
                                Map.findWithDefault
                                    Map.empty
                                    node
                                    graph

                        (newQueue, newDistances) =
                            foldl'
                                (relax distance)
                                (remaining, distances)
                                adjacent
                     in go newQueue newDistances

    relax
        currentDistance
        (queue, distances)
        (target, weight) =
            let candidate = currentDistance + weight
             in case Map.lookup target distances of
                    Just old
                        | old <= candidate ->
                            (queue, distances)
                    _ ->
                        ( Set.insert (candidate, target) queue
                        , Map.insert target candidate distances
                        )

compressGraph :: Int -> Graph -> Summary
compressGraph n graph =
    Summary
        { size = n
        , connections = compressed
        }
  where
    boundary =
        filter (isBoundary n) $
            Map.keys graph

    boundarySet = Set.fromList boundary

    connectionsFrom start =
        let distances = dijkstra graph start
         in Map.filterWithKey
                ( \target _ ->
                    target /= start
                        && Set.member target boundarySet
                )
                distances

    compressed =
        Map.fromList
            [ (start, reachable)
            | start <- boundary
            , let reachable = connectionsFrom start
            , not (Map.null reachable)
            ]

summarizeMundane :: Room -> Summary
summarizeMundane room =
    compressGraph n graph
  where
    grid = mundane room
    n = length grid

    spaces =
        Set.fromList
            [ (x, y)
            | (y, row) <- zip [0 ..] grid
            , (x, tile) <- zip [0 ..] row
            , tile == Space
            ]

    graph =
        foldl'
            (\g (a, b) -> addEdge a b 1 g)
            emptyGraph
            [ (a, b)
            | a <- Set.toList spaces
            , b <- neighbours a
            , Set.member b spaces
            ]

offsetCoord :: Int -> Int -> Coord -> Coord
offsetCoord ox oy (x, y) =
    (x + ox, y + oy)

summarizeRecursive ::
    SummaryTable -> Room -> Summary
summarizeRecursive previous room =
    compressGraph totalSize completeGraph
  where
    grid = recursive room

    childSize =
        size $ snd $ Map.findMin previous

    totalSize =
        length grid * childSize
    children =
        [ ( x * childSize
          , y * childSize
          , previous Map.! identifier
          )
        | (y, row) <- zip [0 ..] grid
        , (x, identifier) <- zip [0 ..] row
        ]

    internalEdges =
        [ ( offsetCoord ox oy a
          , offsetCoord ox oy b
          , distance
          )
        | (ox, oy, child) <- children
        , (a, b, distance) <-
            graphEdges (connections child)
        ]

    internalGraph =
        foldl'
            (\g (a, b, d) -> addEdge a b d g)
            emptyGraph
            internalEdges

    doorwayEdges =
        [ (a, b)
        | a@(x, y) <- Map.keys internalGraph
        , b <-
            [ (x + 1, y)
            | x `mod` childSize == childSize - 1
            ]
                ++ [ (x, y + 1)
                   | y `mod` childSize == childSize - 1
                   ]
        , Map.member b internalGraph
        ]

    completeGraph =
        foldl'
            (\g (a, b) -> addEdge a b 1 g)
            internalGraph
            doorwayEdges

expandLevel ::
    RoomTable -> SummaryTable -> SummaryTable
expandLevel rooms previous =
    Map.map (summarizeRecursive previous) rooms

expandNTimes :: RoomTable -> Int -> SummaryTable
expandNTimes rooms n =
    iterate
        (expandLevel rooms)
        (Map.map summarizeMundane rooms)
        !! n

shortestPath :: Summary -> Distance
shortestPath summary =
    case candidates of
        [] -> error "No path through workshop"
        xs -> minimum xs
  where
    n = size summary
    graph = connections summary

    candidates =
        [ distance
        | ((x, _), edges) <- Map.toList graph
        , x == 0
        , ((targetX, _), distance) <- Map.toList edges
        , targetX == n - 1
        ]

main :: IO ()
main = do
    contents <- readFile "inputs/12.txt"

    let rooms = parseFile contents
        summaries = expandNTimes rooms 9

        workshop = summaries Map.! 'T'

    putStrLn $
        "Dimensions: "
            ++ show (size workshop, size workshop)

    putStrLn $
        "Boundary vertices: "
            ++ show (Map.size (connections workshop))

    putStrLn $
        "Shortest path: "
            ++ show (shortestPath workshop)