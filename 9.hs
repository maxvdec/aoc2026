{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
import Data.List (find, minimumBy, sort, foldl')
import qualified Data.Array as A
import Data.Array.Unboxed (UArray, (!), (//), listArray)
import Data.Array.ST (STUArray, thaw, freeze, readArray, writeArray)
import Control.Monad.ST (ST, runST)
import Data.Bits
import qualified Data.IntSet as IS
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Set qualified as Set
import System.IO (hSetEncoding, stdout, utf8)

data Trace
    = Vertical
    | Horizontal
    | Obstruction
    | Damaged
    | BelowRight
    | AboveRight
    | BelowLeft
    | AboveLeft
    deriving (Eq, Show)

data TraceDirection
    = TraceUp
    | TraceDown
    | TraceLeft
    | TraceRight
    deriving (Eq, Ord, Show)

type Board = [[Trace]]
type Position = (Int, Int)

allTraces :: [Trace]
allTraces =
    [ Vertical
    , Horizontal
    , BelowRight
    , AboveRight
    , BelowLeft
    , AboveLeft
    ]

allDirections :: [TraceDirection]
allDirections =
    [TraceUp, TraceDown, TraceLeft, TraceRight]

matchTraceToDirections :: Trace -> [TraceDirection]
matchTraceToDirections tr = case tr of
    Vertical -> [TraceUp, TraceDown]
    Horizontal -> [TraceLeft, TraceRight]
    BelowRight -> [TraceDown, TraceRight]
    AboveRight -> [TraceUp, TraceRight]
    BelowLeft -> [TraceDown, TraceLeft]
    AboveLeft -> [TraceUp, TraceLeft]
    _ -> []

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
    _ -> error "Invalid trace character"

traceToChar :: Trace -> Char
traceToChar Vertical = '│'
traceToChar Horizontal = '─'
traceToChar Obstruction = '#'
traceToChar Damaged = '?'
traceToChar BelowRight = '┌'
traceToChar AboveRight = '└'
traceToChar BelowLeft = '┐'
traceToChar AboveLeft = '┘'

boardDimensions :: Board -> (Int, Int)
boardDimensions [] = (0, 0)
boardDimensions (row : rows) =
    (length row, 1 + length rows)

boardPositions :: Board -> [Position]
boardPositions board =
    [ (x, y)
    | y <- [0 .. height - 1]
    , x <- [0 .. width - 1]
    ]
  where
    (width, height) = boardDimensions board

isSafeAccess :: Board -> Position -> Bool
isSafeAccess board (x, y) =
    x >= 0
        && x < width
        && y >= 0
        && y < height
  where
    (width, height) = boardDimensions board

getTrace :: Board -> Position -> Trace
getTrace board (x, y) =
    if isSafeAccess board (x, y)
        then (board !! y) !! x
        else Obstruction

opposite :: TraceDirection -> TraceDirection
opposite TraceUp = TraceDown
opposite TraceDown = TraceUp
opposite TraceLeft = TraceRight
opposite TraceRight = TraceLeft

move :: Position -> TraceDirection -> Position
move (x, y) TraceUp = (x, y - 1)
move (x, y) TraceDown = (x, y + 1)
move (x, y) TraceLeft = (x - 1, y)
move (x, y) TraceRight = (x + 1, y)

-- CONSTRAINTS

possibleTraces :: Board -> Position -> [Trace]
possibleTraces board pos =
    filter isCompatible candidates
  where
    current = getTrace board pos

    candidates
        | current == Damaged = allTraces
        | otherwise = [current]

    isCompatible trace =
        all (checkDirection trace) allDirections

    checkDirection trace direction =
        let neighbour = getTrace board (move pos direction)

            connects =
                direction `elem` matchTraceToDirections trace

            neighbourConnects =
                opposite direction
                    `elem` matchTraceToDirections neighbour
         in case neighbour of
                Damaged -> True
                Obstruction -> not connects
                _ -> connects == neighbourConnects

replaceTrace :: Board -> Position -> Trace -> Board
replaceTrace board pos newTrace =
    [ [ if (x, y) == pos then newTrace else trace
      | (x, trace) <- zip [0 ..] row
      ]
    | (y, row) <- zip [0 ..] board
    ]

isValidBoard :: Board -> Bool
isValidBoard board =
    all
        (\pos -> not (null (possibleTraces board pos)))
        (boardPositions board)

-- CONSTRAINT PROPAGATION (PART ONE)

solveForPosition :: Board -> Position -> Maybe Trace
solveForPosition board pos =
    case possibleTraces board pos of
        [trace] -> Just trace
        _ -> Nothing

solveStep :: Board -> Board
solveStep board =
    [ [ solvePosition (x, y) trace
      | (x, trace) <- zip [0 ..] row
      ]
    | (y, row) <- zip [0 ..] board
    ]
  where
    solvePosition pos Damaged =
        case solveForPosition board pos of
            Just trace -> trace
            Nothing -> Damaged
    solvePosition _ trace = trace

solveBoard :: Board -> Board
solveBoard board =
    let newBoard = solveStep board
     in if newBoard == board
            then board
            else solveBoard newBoard

-- GRAPH TRAVERSAL

tracePositions :: Board -> [Position]
tracePositions board =
    filter
        (\pos -> getTrace board pos /= Obstruction)
        (boardPositions board)

connectedNeighbours :: Board -> Position -> [Position]
connectedNeighbours board pos =
    [ neighbour
    | direction <- matchTraceToDirections (getTrace board pos)
    , let neighbour = move pos direction
    , opposite direction
        `elem` matchTraceToDirections (getTrace board neighbour)
    ]

discoverConnected :: Board -> Position -> Set.Set Position
discoverConnected board start =
    discover [start] Set.empty
  where
    discover [] visited = visited
    discover (pos : remaining) visited
        | Set.member pos visited =
            discover remaining visited
        | otherwise =
            discover
                (connectedNeighbours board pos ++ remaining)
                (Set.insert pos visited)

-- CHECK WHETHER THE WHOLE BOARD IS ONE CIRCUIT

isSingleLoop :: Board -> Bool
isSingleLoop board =
    case tracePositions board of
        [] -> False
        start : remaining ->
            not (Damaged `elem` concat board)
                && isValidBoard board
                && Set.size (discoverConnected board start)
                    == 1 + length remaining

-- DETECT PREMATURE CLOSED LOOPS

hasPrematureLoop :: Board -> Bool
hasPrematureLoop board =
    check knownPositions Set.empty
  where
    total = length (tracePositions board)

    knownPositions =
        filter
            ( \pos ->
                let trace = getTrace board pos
                 in trace /= Damaged && trace /= Obstruction
            )
            (boardPositions board)

    check [] _ = False
    check (pos : remaining) visited
        | Set.member pos visited =
            check remaining visited
        | otherwise =
            let component = discoverConnected board pos

                closed =
                    all
                        ( \p ->
                            length (connectedNeighbours board p) == 2
                        )
                        (Set.toList component)

                premature =
                    closed && Set.size component < total
             in premature
                    || check remaining (Set.union visited component)

-- BACKTRACKING (PART TWO)

findDamaged :: Board -> [Position]
findDamaged board =
    filter
        (\pos -> getTrace board pos == Damaged)
        (boardPositions board)

-- Fast domain solver. A shape is a 4-bit direction mask (U,R,D,L).
-- A domain is a bitset whose bit k means shape k is still possible.
type Domains = UArray Int Int
type Links = A.Array Int [(Int, Int, Int)]

shapeMask :: Trace -> Int
shapeMask Vertical = 5
shapeMask Horizontal = 10
shapeMask BelowRight = 6
shapeMask AboveRight = 3
shapeMask BelowLeft = 12
shapeMask AboveLeft = 9
shapeMask Obstruction = 0
shapeMask Damaged = error "Unresolved trace"

maskTrace :: Int -> Trace
maskTrace 0 = Obstruction
maskTrace 5 = Vertical
maskTrace 10 = Horizontal
maskTrace 6 = BelowRight
maskTrace 3 = AboveRight
maskTrace 12 = BelowLeft
maskTrace 9 = AboveLeft
maskTrace _ = error "Invalid shape"

shapeChoices :: [Int]
shapeChoices = [0,3,5,6,9,10,12]

connectionBits :: Int -> Int
connectionBits d = foldl' (.|.) 0 [bit s | s <- shapeChoices, s .&. d /= 0]

restrictNeighbour :: Int -> Int -> Int -> Int -> Int
restrictNeighbour source d target od
    | source .&. yes == 0 = target .&. complement otherYes
    | source .&. complement yes == 0 = target .&. otherYes
    | otherwise = target
  where
    yes = connectionBits d
    otherYes = connectionBits od

propagate :: Links -> Domains -> [Int] -> Maybe Domains
propagate links domains seeds = runST (propagateST links domains seeds)

propagateST :: forall s. Links -> Domains -> [Int] -> ST s (Maybe Domains)
propagateST links domains seeds = do
    arr <- thaw domains :: ST s (STUArray s Int Int)
    let loop [] = Just <$> freeze arr
        loop (i:rest) = do
            source <- readArray arr i
            if source == 0 then pure Nothing else update source (links A.! i) rest
        update _ [] queue = loop queue
        update source ((j,d,od):ns) queue = do
            old <- readArray arr j
            let new = restrictNeighbour source d old od
            if new == 0 then pure Nothing
            else if new == old then update source ns queue
            else do
                writeArray arr j new
                update source ns (j:queue)
    loop seeds

-- Reject both a closed proper subcycle and a disconnected possible graph.
connectivityOK :: Links -> [Int] -> Domains -> Bool
connectivityOK _ [] _ = False
connectivityOK links active domains =
    IS.size (walk possible (take 1 active) IS.empty) == total
    && noClosed active IS.empty
  where
    total = length active
    possible i = [j | (j,d,od) <- links A.! i,
                   domains ! i .&. connectionBits d /= 0,
                   domains ! j .&. connectionBits od /= 0]
    forced i = [j | (j,d,od) <- links A.! i,
                   domains ! i .&. complement (connectionBits d) == 0,
                   domains ! j .&. complement (connectionBits od) == 0]
    walk _ [] seen = seen
    walk next (i:rest) seen
        | IS.member i seen = walk next rest seen
        | otherwise = walk next (next i ++ rest) (IS.insert i seen)
    noClosed [] _ = True
    noClosed (i:rest) seen
        | IS.member i seen = noClosed rest seen
        | otherwise =
            let component = walk forced [i] IS.empty
                closed = all ((== 2) . length . forced) (IS.toList component)
            in (not closed || IS.size component == total)
                && noClosed rest (IS.union seen component)

solveComplete :: Board -> Maybe Board
solveComplete board
    | w == 0 || h == 0 = Nothing
    | otherwise = do
        reduced <- propagate links initial [0..n-1]
        solved <- search reduced
        pure [[maskTrace (countTrailingZeros (solved ! (y*w+x)))
              | x <- [0..w-1]] | y <- [0..h-1]]
  where
    (w,h) = boardDimensions board
    n = w*h
    bnds = (0,n-1)
    cells = A.listArray bnds (concat board)
    active = [i | i <- [0..n-1], cells A.! i /= Obstruction]
    links = A.listArray bnds [neighbours i | i <- [0..n-1]]
    neighbours i =
        let (y,x) = i `divMod` w
        in [(j,d,od) | (ok,j,d,od) <-
                [(y>0,i-w,1,4),(x+1<w,i+1,2,8),
                 (y+1<h,i+w,4,1),(x>0,i-1,8,2)], ok]
    initial = listArray bnds [domain i | i <- [0..n-1]] :: Domains
    domain i =
        let allowed = foldl' (.|.) 0 [d | (j,d,_) <- links A.! i,
                                            cells A.! j /= Obstruction]
            shapes = case cells A.! i of
                Damaged -> tail shapeChoices
                t -> [shapeMask t]
        in foldl' (.|.) 0 [bit s | s <- shapes, s .&. allowed == s]
    search domains
        | not (connectivityOK links active domains) = Nothing
        | otherwise = case [i | i <- active, popCount (domains ! i) > 1] of
            [] -> Just domains
            choices ->
                let i = minimumBy (comparing (popCount . (domains !))) choices
                    options = [bit s | s <- shapeChoices, testBit (domains ! i) s]
                    attempt option = do
                        next <- propagate links (domains // [(i,option)]) [i]
                        search next
                in listToMaybe (mapMaybe attempt options)

-- PRINTING TIME

positionFactor :: Position -> Int
positionFactor (x, y) =
    1 + y + 1000 * x

printTime :: Trace -> Position -> Int
printTime trace pos =
    matchTraceToMicroseconds trace * positionFactor pos

boardPrintTime :: Board -> Int
boardPrintTime board =
    sum
        [ printTime trace (x, y)
        | (y, row) <- zip [0 ..] board
        , (x, trace) <- zip [0 ..] row
        ]

printBoard :: Board -> IO ()
printBoard board =
    mapM_ (putStrLn . map traceToChar) board

-- MAIN

main :: IO ()
main = do
    hSetEncoding stdout utf8

    contents <- readFile "inputs/9.txt"

    let board =
            map (map characterToTrace) (lines contents)

    let partiallySolved = solveBoard board

    putStrLn "PART ONE:"
    printBoard partiallySolved
    print (boardPrintTime partiallySolved)

    putStrLn "\nPART TWO:"

    case solveComplete partiallySolved of
        Nothing ->
            putStrLn "No valid circuit found"
        Just solved -> do
            printBoard solved
            print (boardPrintTime solved)