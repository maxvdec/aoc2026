import Data.List (find, sortOn)
import Data.Maybe (fromMaybe)
import Debug.Trace (trace, traceShowId)

-- Follow a series of waypoints
-- Red, Orange, Yellow, Green, Blue and Violet

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Eq, Show)

double_pattern :: [Waypoint]
double_pattern =
    [Red, Orange, Yellow, Green, Blue, Violet, Red, Orange, Yellow, Green, Blue, Violet]

steps :: Waypoint -> Waypoint -> [Waypoint]
steps start end =
    let first = dropWhile (/= start) double_pattern
     in [start] ++ takeWhile (/= end) (drop 1 first)

puzzle :: [Waypoint] -> Int -> Int
puzzle [a] dist = dist
puzzle (waypoint : waypoints) dist =
    let necessarySteps = steps waypoint (head waypoints)
        count = length necessarySteps
     in puzzle waypoints (dist + count)

-- For part 2: I have a stocked number of moves and we need to rearrage them.

counts :: (Eq a) => [a] -> [(a, Int)]
counts [] = []
counts (x : xs) =
    let elements = length (filter (== x) xs) + 1
        rest = filter (/= x) xs
     in [(x, elements)] ++ counts rest

pickBestMovement :: Waypoint -> [Waypoint] -> Waypoint
pickBestMovement current available =
    let pairs = map (\movement -> (movement, length (steps current movement))) available
     in (fst . last . sortOn snd) pairs

orderWaypoints :: Waypoint -> [(Waypoint, Int)] -> [Waypoint]
orderWaypoints current [] = []
orderWaypoints current validMovements =
    let available = map fst validMovements
        best = pickBestMovement current available
        bestPair = fromMaybe (Red, 0) (find (\x -> fst x == best) validMovements)
        newPairReplacement = if (snd bestPair) - 1 <= 0 then [] else [(fst bestPair, (snd bestPair) - 1)]
        newOccurrences = (filter (\x -> fst x /= best) validMovements) ++ newPairReplacement
     in [best] ++ orderWaypoints best newOccurrences

-- Other fucntions

charToWaypoint :: Char -> Waypoint
charToWaypoint c = case c of
    'r' -> Red
    'o' -> Orange
    'y' -> Yellow
    'g' -> Green
    'b' -> Blue
    'v' -> Violet
    _ -> error "Chracter has not been found"

waypointToChar :: Waypoint -> Char
waypointToChar waypoint = case waypoint of
    Red -> 'r'
    Orange -> 'o'
    Yellow -> 'y'
    Green -> 'g'
    Blue -> 'b'
    Violet -> 'v'

main :: IO ()
main = do
    contents <- readFile "inputs/2.txt"
    let waypoints = map charToWaypoint contents
    let validMovements = counts waypoints
    let ordered = orderWaypoints Red validMovements
    let orderedMovementString = map waypointToChar ordered
    let thatDistance = puzzle ([Red] ++ ordered) 0
    print validMovements
    print orderedMovementString
    print thatDistance