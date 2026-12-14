-- There are robots '@', paths '.', crystals '#' and shelters 'S', minimize the paths

import Data.Array (Array, listArray, (!))
import Data.Bits
import Data.IntMap.Strict qualified as IntMap
import Data.List (foldl')
import Data.List.Split (splitOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)

data Cell = Path | Crystal | Robot | Shelter
    deriving (Eq)
type Region = [[Cell]]
type Coord = (Int, Int)

data Direction = North | South | East | West

matchCharacterToCell :: Char -> Cell
matchCharacterToCell c = case c of
    '#' -> Crystal
    '.' -> Path
    '@' -> Robot
    'S' -> Shelter

isSafeAccess :: Region -> (Int, Int) -> Bool
isSafeAccess region (x, y) =
    let maxY = (length region) - 1
        maxX = (length (region !! 0)) - 1
     in x <= maxX && y <= maxY

getCellForCoords :: Region -> (Int, Int) -> Maybe Cell
getCellForCoords region (x, y)
    | isSafeAccess region (x, y) = Just ((region !! y) !! x)
    | otherwise = Nothing

neighbours :: Region -> Coord -> [Coord]
neighbours region (x, y) =
    filter
        isWalkable
        [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
  where
    isWalkable coord = case getCellForCoords region coord of
        Just Crystal -> False
        Nothing -> False
        _ -> True

bfs :: Region -> [Coord] -> Set.Set Coord -> Int -> Maybe Int
bfs region frontier visited distance
    | null frontier = Nothing
    | any isShelter frontier = Just distance
    | otherwise =
        bfs region nextFrontier nextVisited (distance + 1)
  where
    isShelter coord = case getCellForCoords region coord of
        Just Shelter -> True
        _ -> False

    candidates = concatMap (neighbours region) frontier
    newCoords = Set.difference (Set.fromList candidates) visited
    nextFrontier = Set.toList newCoords
    nextVisited = Set.union visited newCoords

shortestPath :: Region -> Coord -> Maybe Int
shortestPath region start =
    bfs region [start] (Set.singleton start) 0

findRobots :: Region -> [Coord]
findRobots region =
    [ (x, y)
    | (y, row) <- zip [0 ..] region
    , (x, cell) <- zip [0 ..] row
    , cell == Robot
    ]

solveRegion :: Region -> Maybe Int
solveRegion region =
    sum <$> traverse (shortestPath region) (findRobots region)

parseRegionLine :: String -> [Cell]
parseRegionLine = map matchCharacterToCell

parseRegions :: String -> [Region]
parseRegions str =
    let blocks = splitOn "\n\n" str
     in map (\x -> map parseRegionLine (lines x)) blocks

type State = Integer

data Board = Board
    { movementTables :: [Array Int Int]
    , shelterMask :: Integer
    , initialMask :: Integer
    , shelterDistances :: Array Int Int
    }

occupiedCells :: Integer -> [Int]
occupiedCells = chunks 0
  where
    chunks _ 0 = []
    chunks offset value =
        extract offset (fromIntegral value :: Word64)
            ++ chunks (offset + 64) (shiftR value 64)

    extract _ 0 = []
    extract offset word =
        let index = countTrailingZeros word
         in (offset + index)
                : extract offset (clearBit word index)

calculateDistances ::
    [Array Int Int] ->
    [Int] ->
    IntMap.IntMap Int
calculateDistances tables shelters =
    go initialQueue initialDistances
  where
    initialQueue = Seq.fromList shelters

    initialDistances =
        IntMap.fromList [(s, 0) | s <- shelters]

    go queue distances =
        case Seq.viewl queue of
            Seq.EmptyL -> distances
            current Seq.:< remaining ->
                let distance = distances IntMap.! current

                    visit (q, ds) destination
                        | IntMap.member destination ds =
                            (q, ds)
                        | otherwise =
                            ( q Seq.|> destination
                            , IntMap.insert
                                destination
                                (distance + 1)
                                ds
                            )

                    neighbours' =
                        [ table ! current
                        | table <- tables
                        ]

                    (nextQueue, nextDistances) =
                        foldl'
                            visit
                            (remaining, distances)
                            neighbours'
                 in go nextQueue nextDistances

prepareBoard :: Region -> Board
prepareBoard region =
    Board tables shelters robots distances
  where
    cells =
        [ ((x, y), cell)
        | (y, row) <- zip [0 ..] region
        , (x, cell) <- zip [0 ..] row
        , cell /= Crystal
        ]

    numbered = zip [0 ..] cells

    count = length cells

    coordToIndex =
        Map.fromList
            [ (coord, i)
            | (i, (coord, _)) <- numbered
            ]

    directions =
        [(0, -1), (0, 1), (1, 0), (-1, 0)]

    createTable (dx, dy) =
        listArray
            (0, count - 1)
            [ Map.findWithDefault
                i
                (x + dx, y + dy)
                coordToIndex
            | (i, ((x, y), _)) <- numbered
            ]

    tables = map createTable directions

    shelterIndices =
        [ i
        | (i, (_, cell)) <- numbered
        , cell == Shelter
        ]

    robotIndices =
        [ i
        | (i, (_, cell)) <- numbered
        , cell == Robot
        ]

    shelters = foldl' setBit 0 shelterIndices
    robots = foldl' setBit 0 robotIndices

    distanceMap =
        calculateDistances tables shelterIndices

    distances =
        listArray
            (0, count - 1)
            [ IntMap.findWithDefault (-1) i distanceMap
            | i <- [0 .. count - 1]
            ]

broadcastFast :: Array Int Int -> [Int] -> State
broadcastFast table =
    foldl'
        ( \mask position ->
            setBit mask (table ! position)
        )
        0

heuristic :: Board -> State -> Maybe Int
heuristic board state =
    foldl' step (Just 0) (occupiedCells state)
  where
    step Nothing _ = Nothing
    step (Just best) position =
        let distance = shelterDistances board ! position
         in if distance < 0
                then Nothing
                else Just (max best distance)

type Queue = Set (Int, Int, State)
type Costs = Map.Map State Int

aStar :: Board -> Queue -> Costs -> Maybe Int
aStar board queue costs =
    case Set.minView queue of
        Nothing -> Nothing
        Just ((_, negativeCost, state), remaining)
            | Map.lookup state costs /= Just cost ->
                aStar board remaining costs
            | state .&. shelterMask board == state ->
                Just cost
            | otherwise ->
                aStar board nextQueue nextCosts
          where
            cost = negate negativeCost
            newCost = cost + 1

            positions = occupiedCells state

            candidates =
                map
                    (\table -> broadcastFast table positions)
                    (movementTables board)

            visit (q, cs) candidate
                | maybe
                    False
                    (<= newCost)
                    (Map.lookup candidate cs) =
                    (q, cs)
                | otherwise =
                    case heuristic board candidate of
                        Nothing -> (q, cs)
                        Just h ->
                            ( Set.insert
                                (newCost + h, negate newCost, candidate)
                                q
                            , Map.insert candidate newCost cs
                            )

            (nextQueue, nextCosts) =
                foldl' visit (remaining, costs) candidates

solveRegion2 :: Region -> Maybe Int
solveRegion2 region = do
    let board = prepareBoard region
    let start = initialMask board

    h <- heuristic board start

    aStar
        board
        (Set.singleton (h, 0, start))
        (Map.singleton start 0)

main :: IO ()
main = do
    contents <- readFile "inputs/10.txt"
    let regions = parseRegions contents

    let solutions1 = traverse solveRegion regions
    let solutions2 = traverse solveRegion2 regions

    putStrLn "Part One:"
    print (product <$> solutions1)

    putStrLn "Part Two:"
    print (product <$> solutions2)