import Data.Char
import Data.List
import Data.List.Split
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set qualified as Set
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

dependencies :: Waypoint -> [Identifier]
dependencies (Waypoint _ (Absolute _)) = []
dependencies (Waypoint _ (Between (a, b))) = [a, b]
dependencies (Waypoint _ (From (_, _, a))) = [a]

discoverUsed :: [Waypoint] -> Identifier -> Maybe (Set.Set Identifier)
discoverUsed waypoints ident = do
    waypoint <- findWaypointFromIdentifier ident waypoints

    let deps = dependencies waypoint

    sets <- mapM (discoverUsed waypoints) deps

    pure (Set.insert ident (Set.unions sets))

eliminateUnused :: [Waypoint] -> Identifier -> Maybe [Waypoint]
eliminateUnused waypoints root = do
    used <- discoverUsed waypoints root

    pure (filter (\w -> Set.member (identifier w) used) waypoints)

findWaypointFromIdentifier :: Identifier -> [Waypoint] -> Maybe Waypoint
findWaypointFromIdentifier iden waypoints = find (\x -> (identifier x) == iden) waypoints

midpoint :: (Int, Int) -> (Int, Int) -> (Int, Int)
midpoint (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

replaceWaypointPosition :: [Waypoint] -> Identifier -> (Int, Int) -> [Waypoint]
replaceWaypointPosition waypoints ident newPos =
    map
        ( \w ->
            if identifier w == ident
                then w{location = Absolute newPos}
                else w
        )
        waypoints

evaluateWaypoint :: Waypoint -> [Waypoint] -> Maybe (Int, Int)
evaluateWaypoint (Waypoint _ (Absolute pos)) _ =
    Just pos
evaluateWaypoint (Waypoint _ (Between (a, b))) waypoints = do
    pointA <- findWaypointFromIdentifier a waypoints
    pointB <- findWaypointFromIdentifier b waypoints

    posA <- evaluateWaypoint pointA waypoints
    posB <- evaluateWaypoint pointB waypoints

    pure (midpoint posA posB)
evaluateWaypoint (Waypoint _ (From (dx, dy, ident))) waypoints = do
    pointStart <- findWaypointFromIdentifier ident waypoints
    (x, y) <- evaluateWaypoint pointStart waypoints

    pure (x + dx, y + dy)

evaluateAllWaypoints :: [Waypoint] -> [(Int, Int)]
evaluateAllWaypoints waypoints =
    mapMaybe (\w -> evaluateWaypoint w waypoints) waypoints

solve :: [Waypoint] -> Maybe (Int, Int)
solve waypoints = do
    shovel <- findWaypointFromIdentifier "SHOVEL" waypoints
    evaluateWaypoint shovel waypoints

plot :: FilePath -> [(Int, Int)] -> IO ()
plot filename points =
    writeFile filename $
        unlines
            [ [ if (x, y) `elem` points then '#' else '.'
              | x <- [minX .. maxX]
              ]
            | y <- reverse [minY .. maxY]
            ]
  where
    minX = minimum (map fst points)
    maxX = maximum (map fst points)
    minY = minimum (map snd points)
    maxY = maximum (map snd points)

plotSVG :: FilePath -> [(Int, Int)] -> IO ()
plotSVG _ [] = putStrLn "No valid points to plot"
plotSVG filename points =
    writeFile filename $
        unlines $
            [ "<svg xmlns=\"http://www.w3.org/2000/svg\""
            , "width=\"1000\" height=\"1000\""
            , "viewBox=\"" ++ viewBox ++ "\">"
            , "<g fill=\"black\">"
            ]
                ++ map drawPoint points
                ++ ["</g>", "</svg>"]
  where
    minX = minimum (map fst points)
    maxX = maximum (map fst points)
    minY = minimum (map snd points)
    maxY = maximum (map snd points)

    width = maxX - minX
    height = maxY - minY

    radius = fromIntegral (max width height) / 400 :: Double
    padding = ceiling (radius * 4) :: Int

    viewBox =
        unwords $
            map
                show
                [ minX - padding
                , -maxY - padding
                , width + 2 * padding
                , height + 2 * padding
                ]

    drawPoint (x, y) =
        "<circle cx=\""
            ++ show x
            ++ "\" cy=\""
            ++ show (-y)
            ++ "\" r=\""
            ++ show radius
            ++ "\" />"

-- BURIED INTO X
main :: IO ()
main = do
    contents <- readFile "inputs/7.txt"

    let rawWaypoints =
            catMaybes (map waypointFromString (lines contents))

    let solution = solve rawWaypoints
    let evaluated = evaluateAllWaypoints rawWaypoints

    print solution
    print (length evaluated)

    plotSVG "outputs/7.svg" evaluated