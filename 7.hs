import Data.Char
import Data.List
import Data.List.Split
import Data.Maybe (catMaybes)
import Debug.Trace (traceShow, traceShowId)

-- Locations named with an identifier and two coordinates X and Y
-- Locations can be:
-- ABSOLUTE -> (x, y)
-- BETWEEN -> (A, B)
-- FROM -> is OFFSET (x, y, A)

thrd :: (a, b, c) -> c
thrd (_, _, c) = c

contains :: (Eq a) => [a] -> a -> Bool
contains array elem = any (== elem) array

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

type Identifier = String

data Location
    = Absolute (Int, Int)
    | Between (Identifier, Identifier)
    | From (Int, Int, Identifier)
    deriving (Show, Eq)

data Waypoint = Waypoint
    { identifier :: Identifier
    , location :: Location
    }
    deriving (Show, Eq)

waypointFromString :: String -> Maybe Waypoint
waypointFromString str
    | not ("is" `isInfixOf` str) = Nothing
    | otherwise =
        let ident = (splitOn "is" str) !! 0
            coordinates = (splitOn "is" str) !! 1
         in Just
                ( Waypoint
                    { identifier = trim ident
                    , location = parseLocation coordinates
                    }
                )
  where
    parseLocation coords =
        if "at" `isInfixOf` coords
            then
                -- ABSOLUTE
                let numbers = drop 2 (trim coords)
                    splittedNumbers = splitOn "," numbers
                    coordinates :: [Int] = map (read) splittedNumbers
                 in Absolute (coordinates !! 0, coordinates !! 1)
            else
                if "between" `isInfixOf` coords
                    -- BETWEEN
                    then
                        let firstIdentifier = dropWhile (not . isUpper) coords
                            newIdentifiers = splitOn "and" firstIdentifier
                            coordinates :: [String] = map (trim) newIdentifiers
                         in Between (coordinates !! 0, coordinates !! 1)
                    else
                        -- FROM SOMETHING
                        let numbers = drop 2 (trim coords)
                            isolatedNumbers = trim (dropWhileEnd (not . isDigit) coords)
                            splittedNumbers = splitOn "," isolatedNumbers
                            offset :: [Int]
                            offset = map (read . dropWhile (== '+') . trim) splittedNumbers
                            waypoint = dropWhile (not . isUpperCase) coords
                         in From (offset !! 0, offset !! 1, waypoint)

findWaypointFromIdentifier :: Identifier -> [Waypoint] -> Waypoint
findWaypointFromIdentifier iden waypoints =
    let fstWaypoint = find (\x -> (identifier x) == iden) waypoints
     in case fstWaypoint of
            Nothing -> error ("Waypoint " ++ show iden ++ " not present in the list")
            Just waypoint -> waypoint

midpoint :: (Int, Int) -> (Int, Int) -> (Int, Int)
midpoint (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

evaluateWaypoint :: Waypoint -> [Waypoint] -> (Int, Int)
evaluateWaypoint (Waypoint _ (Absolute (a, b))) _ = (a, b)
evaluateWaypoint (Waypoint _ (Between (pointAIden, pointBIden))) waypoints =
    let pointA = findWaypointFromIdentifier pointAIden waypoints
        pointB = findWaypointFromIdentifier pointBIden waypoints
        posA = evaluateWaypoint pointA waypoints
        posB = evaluateWaypoint pointB waypoints
        mid = midpoint posA posB
     in mid
evaluateWaypoint (Waypoint _ (From (dx, dy, iden))) waypoints =
    let pointStart = findWaypointFromIdentifier iden waypoints
        pos = evaluateWaypoint pointStart waypoints
     in ((fst pos) + dx, (snd pos) + dy)

solve :: [Waypoint] -> (Int, Int)
solve waypoints =
    let shovel = findWaypointFromIdentifier "SHOVEL" waypoints
     in evaluateWaypoint shovel waypoints

main :: IO ()
main = do
    contents <- readFile "inputs/7.txt"
    let waypoints = catMaybes (map waypointFromString (lines contents))
    let solution = solve waypoints
    print waypoints
    print solution
