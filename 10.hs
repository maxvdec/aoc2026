-- There are robots '@', paths '.', crystals '#' and shelters 'S', minimize the paths

import Data.List.Split (splitOn)
import Data.Maybe (catMaybes)
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set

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

main :: IO ()
main = do
    contents <- readFile "inputs/10.txt"
    let regions = parseRegions contents
    let solutions = map solveRegion regions
    print solutions
    let result = foldl (*) 1 (catMaybes solutions)
    print result