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

main :: IO ()
main = do
    contents <- readFile "inputs/6.txt"
    let rawLights = map parseLight (lines contents)
    let lights = updateLights rawLights
    let corners = filter isCorner lights
    let solution = solve lights
    print lights
    print corners
    print solution
