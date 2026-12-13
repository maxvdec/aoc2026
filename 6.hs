import Data.List (find, nub)
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

-- Lights have an ID - dash and then the lights to which it connects to
-- We have to make out a grid and get the center one

data Light = Light
    { lightId :: Int
    , connections :: [Int]
    }
    deriving (Show, Eq)

defaultLight =
    Light
        { lightId = 0
        , connections = []
        }

parseLight :: String -> Light
parseLight str =
    let id = read ((splitOn "-" str) !! 0)
        rest = (splitOn "-" str) !! 1
        numbers = splitOn "," rest
        lightConnections = map (read) numbers
     in Light
            { lightId = id
            , connections = lightConnections
            }

isCorner :: Light -> Bool
isCorner l = length (connections l) == 2

isEdge :: Light -> Bool
isEdge l = length (connections l) == 3

isInside :: Light -> Bool
isInside l = length (connections l) == 4

findAllConnectionsForLight :: Light -> [Light] -> Light
findAllConnectionsForLight l lights =
    let otherLights = filter (\x -> any (== lightId l) (connections x)) lights
        ids = map lightId otherLights
     in l
            { connections = (connections l) ++ ids
            }

findMissingLights :: [Light] -> [Int]
findMissingLights lights =
    let allConnections = concat (map connections lights)
        allIds = map lightId lights
        removedDuplicates = nub allConnections
     in filter (`notElem` allIds) removedDuplicates

updateLights :: [Light] -> [Light]
updateLights lights =
    let presentLights = map (\x -> findAllConnectionsForLight x lights) lights
        unpresentLightsIds = findMissingLights lights
        unpresentLights = map (\x -> Light{lightId = x, connections = []}) unpresentLightsIds
        unpresentLightsFull = map (\x -> findAllConnectionsForLight x lights) unpresentLights
     in presentLights ++ unpresentLightsFull

discoverNeighbours :: [Light] -> Set Int -> Int -> Set Int
discoverNeighbours lights discovered n =
    let neighbourLights = connections (fromMaybe defaultLight (find (\x -> lightId x == n) lights))
        newSet = Set.union discovered (Set.fromList neighbourLights)
     in Set.difference newSet discovered

discoverAllNeighbours :: [Light] -> Set Int -> Set Int -> Int -> Map.Map Int Int -> Map.Map Int Int
discoverAllNeighbours lights discovered explorable distance distances =
    let explorableList = Set.toList explorable
        newNeighbours = map (discoverNeighbours lights discovered) explorableList
        combinedNew = Set.unions newNeighbours
        newDistances = Map.fromList (map (\x -> (x, distance + 1)) (Set.toList combinedNew))
        updatedDistances = Map.union distances newDistances
     in if Set.null combinedNew
            then distances
            else discoverAllNeighbours lights (Set.union discovered combinedNew) combinedNew (distance + 1) updatedDistances

solve :: [Light] -> Light
solve lights =
    let corners = filter isCorner lights
        candidates =
            filter
                (\x -> not (isCorner x) && not (isEdge x))
                lights

        distancesFrom corner =
            discoverAllNeighbours
                lights
                (Set.singleton (lightId corner))
                (Set.singleton (lightId corner))
                0
                (Map.singleton (lightId corner) 0)

        distances = map distancesFrom corners

        isCenter light =
            let ds =
                    map
                        (Map.! lightId light)
                        distances
             in length (nub ds) == 1
     in head (filter isCenter candidates)

type Coord = (Int, Int)

distancesFrom :: [Light] -> Int -> Map.Map Int Int
distancesFrom lights n =
    discoverAllNeighbours
        lights
        (Set.singleton n)
        (Set.singleton n)
        0
        (Map.singleton n 0)

reconstructGrid :: [Light] -> Map.Map Int Coord
reconstructGrid lights =
    let corners = filter isCorner lights

        cornerA = lightId (head corners)
        distancesA = distancesFrom lights cornerA

        otherCorners = filter (/= cornerA) (map lightId corners)

        side = minimum (map (distancesA Map.!) otherCorners)

        cornerB =
            head
                (filter (\x -> distancesA Map.! x == side) otherCorners)

        distancesB = distancesFrom lights cornerB

        coordinates n =
            let da = distancesA Map.! n
                db = distancesB Map.! n
                x = (da - db + side) `div` 2
                y = (da + db - side) `div` 2
             in (x, y)
     in Map.fromList
            [(lightId l, coordinates (lightId l)) | l <- lights]

orientations :: [Coord -> Coord]
orientations =
    [ \(x, y) -> (x, y)
    , \(x, y) -> (-y, x)
    , \(x, y) -> (-x, -y)
    , \(x, y) -> (y, -x)
    , \(x, y) -> (-x, y)
    , \(x, y) -> (-y, -x)
    , \(x, y) -> (x, -y)
    , \(x, y) -> (y, x)
    ]

addCoords :: Coord -> Coord -> Coord
addCoords (x, y) (a, b) = (x + a, y + b)

subtractCoords :: Coord -> Coord -> Coord
subtractCoords (x, y) (a, b) = (x - a, y - b)

orientGrid :: Map.Map Int Coord -> Map.Map Int Coord
orientGrid grid =
    let orient transformation =
            let rotated = Map.map transformation grid

                translation =
                    subtractCoords (47, 30) (rotated Map.! 1)
             in Map.map (addCoords translation) rotated

        possibleGrids = map orient orientations

        matches grid =
            grid Map.! 1 == (47, 30)
                && grid Map.! 2 == (29, 59)
                && grid Map.! 3 == (56, 35)
     in fromMaybe
            (error "No valid orientation found")
            (find matches possibleGrids)

solve2 :: [Light] -> Coord
solve2 lights =
    let grid = reconstructGrid lights
        orientedGrid = orientGrid grid
     in orientedGrid Map.! 2026

main :: IO ()
main = do
    contents <- readFile "inputs/6.txt"
    let rawLights = map parseLight (lines contents)
    let lights = updateLights rawLights
    let corners = filter isCorner lights
    let solution = solve lights
    let secondSolution = solve2 lights
    print lights
    print corners
    print solution
    print secondSolution
