-- Follow a series of waypoints
-- Red, Orange, Yellow, Green, Blue and Violet

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Eq)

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

charToWaypoint :: Char -> Waypoint
charToWaypoint c = case c of
    'r' -> Red
    'o' -> Orange
    'y' -> Yellow
    'g' -> Green
    'b' -> Blue
    'v' -> Violet
    _ -> error "Chracter has not been found"

main :: IO ()
main = do
    contents <- readFile "inputs/2.txt"
    let waypoints = map charToWaypoint contents
    let result = puzzle ([Red] ++ waypoints) 0
    print result