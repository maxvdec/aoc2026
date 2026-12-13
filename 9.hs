import Data.List (delete, sort)
import Data.Maybe (fromMaybe)
import System.IO (hSetEncoding, stdout, utf8)

-- Mainboard is mistaken
-- # is OBSTRUCTION
-- . IS DAMAGED

{- | is VERTICAL
- is HORIZONTAL
F is BELOW + RIGHT
7 is BLOW + LEFT
L is ABOVE + RIGHT
J is ABOVE + LEFT
-}
data Trace
    = Vertical
    | Horizontal
    | Obstruction
    | Damaged
    | BelowRight
    | AboveRight
    | BelowLeft
    | AboveLeft
    deriving (Eq)

data TraceDirection = TraceUp | TraceDown | TraceLeft | TraceRight
    deriving (Eq, Ord)

matchTraceToDirections :: Trace -> [TraceDirection]
matchTraceToDirections tr = case tr of
    Vertical -> [TraceUp, TraceDown]
    Horizontal -> [TraceLeft, TraceRight]
    Obstruction -> []
    Damaged -> []
    BelowRight -> [TraceDown, TraceRight]
    AboveRight -> [TraceUp, TraceRight]
    BelowLeft -> [TraceDown, TraceLeft]
    AboveLeft -> [TraceUp, TraceLeft]

matchTraceToMicroseconds :: Trace -> Int
matchTraceToMicroseconds tr = case tr of
    Vertical -> 2
    Horizontal -> 3
    BelowRight -> 5
    BelowLeft -> 7
    AboveRight -> 11
    AboveLeft -> 13
    _ -> 0

characterToTrace :: Char -> Trace
characterToTrace c = case c of
    '#' -> Obstruction
    '.' -> Damaged
    '|' -> Vertical
    '-' -> Horizontal
    'F' -> BelowRight
    '7' -> BelowLeft
    'L' -> AboveRight
    'J' -> AboveLeft

type Board = [[Trace]]

boardDimensions :: Board -> (Int, Int)
boardDimensions b = (length (head b), length b)

isEdge :: Board -> (Int, Int) -> Bool
isEdge board (x, y) =
    let dimensions = boardDimensions board
     in (x == 0 && y == 0) || (x == fst dimensions && y == 0) || (x == 0 && y == snd dimensions) || (x, y) == dimensions

matchEdgeToTrace :: (Int, Int) -> Trace
matchEdgeToTrace pos =
    case pos of
        (0, 0) -> BelowRight
        (0, _) -> AboveRight
        (_, 0) -> BelowLeft
        (_, _) -> AboveLeft

data DirectionPossibility = Discarded | TracePresent | NothingPresent
    deriving (Eq)

opposite :: TraceDirection -> TraceDirection
opposite TraceUp = TraceDown
opposite TraceDown = TraceUp
opposite TraceLeft = TraceRight
opposite TraceRight = TraceLeft

checkDirectionsForPosition :: Board -> (Int, Int) -> [DirectionPossibility] -- TOP, RIGHT, BOTTOM, LEFT (CLOCKWISE)
checkDirectionsForPosition board (x, y) =
    let top = checkSide 0
        right = checkSide 1
        bottom = checkSide 2
        left = checkSide 3
     in [top, right, bottom, left]
  where
    isSafeAccess :: (Int, Int) -> Bool
    isSafeAccess (x, y) =
        x >= 0
            && x < width
            && y >= 0
            && y < height
      where
        (width, height) = boardDimensions board

    nToTraceDirection :: Int -> TraceDirection
    nToTraceDirection n = case n of
        0 -> TraceUp
        1 -> TraceRight
        2 -> TraceDown
        3 -> TraceLeft

    checkCell :: (Int, Int) -> Int -> DirectionPossibility
    checkCell (x, y) n =
        let contents = (board !! y) !! x
         in case contents of
                Obstruction -> Discarded
                Damaged -> NothingPresent
                other -> if opposite (nToTraceDirection n) `elem` matchTraceToDirections other then TracePresent else Discarded

    checkSide :: Int -> DirectionPossibility
    checkSide n = case n of
        0 ->
            let newPosition = (x, y - 1)
                isSafe = isSafeAccess newPosition
             in if isSafe
                    then
                        checkCell newPosition n
                    else Discarded
        1 ->
            let newPosition = (x + 1, y)
                isSafe = isSafeAccess newPosition
             in if isSafe
                    then
                        checkCell newPosition n
                    else Discarded
        2 ->
            let newPosition = (x, y + 1)
                isSafe = isSafeAccess newPosition
             in if isSafe
                    then
                        checkCell newPosition n
                    else Discarded
        3 ->
            let newPosition = (x - 1, y)
                isSafe = isSafeAccess newPosition
             in if isSafe
                    then
                        checkCell newPosition n
                    else Discarded

directionsToTrace :: [TraceDirection] -> Trace
directionsToTrace dirs =
    case sort dirs of
        [TraceUp, TraceDown] -> Vertical
        [TraceLeft, TraceRight] -> Horizontal
        [TraceUp, TraceRight] -> AboveRight
        [TraceUp, TraceLeft] -> AboveLeft
        [TraceDown, TraceRight] -> BelowRight
        [TraceDown, TraceLeft] -> BelowLeft
        _ -> Damaged

tracePresentToDirection :: [DirectionPossibility] -> [TraceDirection]
tracePresentToDirection possibilities =
    [ direction
    | (possibility, direction) <- zip possibilities directions
    , possibility == TracePresent
    ]
  where
    directions = [TraceUp, TraceRight, TraceDown, TraceLeft]

positionFactor :: (Int, Int) -> Int
positionFactor (x, y) = 1 + x + 1000 * y

printTime :: Trace -> (Int, Int) -> Int
printTime trace pos =
    matchTraceToMicroseconds trace * positionFactor pos

boardPrintTime :: Board -> Int
boardPrintTime board =
    sum
        [ printTime trace (x, y)
        | (x, row) <- zip [0 ..] board
        , (y, trace) <- zip [0 ..] row
        ]

solveForPosition :: Board -> (Int, Int) -> Maybe Trace
solveForPosition board pos
    | length confirmed == 2 =
        Just (directionsToTrace confirmed)
    | length possible == 2 =
        Just (directionsToTrace possible)
    | otherwise = Nothing
  where
    possibilities = checkDirectionsForPosition board pos

    directions = [TraceUp, TraceRight, TraceDown, TraceLeft]

    pairs = zip possibilities directions

    confirmed =
        [d | (p, d) <- pairs, p == TracePresent]

    possible =
        [d | (p, d) <- pairs, p /= Discarded]

solveStep :: Board -> Board
solveStep board =
    [ [ solvePosition (x, y) trace
      | (x, trace) <- zip [0 ..] row
      ]
    | (y, row) <- zip [0 ..] board
    ]
  where
    solvePosition pos Damaged =
        fromMaybe Damaged (solveForPosition board pos)
    solvePosition _ trace = trace

solveBoard :: Board -> Board
solveBoard board =
    let newBoard = solveStep board
     in if newBoard == board
            then board
            else solveBoard newBoard

traceToChar :: Trace -> Char
traceToChar Vertical = '│'
traceToChar Horizontal = '─'
traceToChar Obstruction = '#'
traceToChar Damaged = '?'
traceToChar BelowRight = '┌'
traceToChar AboveRight = '└'
traceToChar BelowLeft = '┐'
traceToChar AboveLeft = '┘'

printBoard :: Board -> IO ()
printBoard board =
    mapM_ (putStrLn . map traceToChar) board

main :: IO ()
main = do
    hSetEncoding stdout utf8
    contents <- readFile "inputs/9.txt"
    let board = map (\x -> map characterToTrace x) (lines contents)
    let solvedBoard = solveBoard board
    printBoard solvedBoard
    print (boardPrintTime solvedBoard)