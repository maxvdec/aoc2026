import Data.Char (isNumber)
import Data.List
import Data.Maybe (catMaybes)
import Debug.Trace (traceId)

-- A computer with an accumulator
-- Can do basically two operations: ADD and SUBTRACT
-- And can have two conditions: GREATER or LESS

data Condition = Greater Int | Less Int
    deriving (Eq, Show)
data Operation = Add Int | Subtract Int
    deriving (Eq, Show)

type Instruction = (Operation, Maybe Condition)

replace :: String -> Char -> Char -> String
replace str a b = map (\x -> if x == a then b else x) str

contains :: String -> Char -> Bool
contains str c = any (== c) str

parseLine :: String -> Maybe Instruction
parseLine str = case words str of
    ["acc", "=", "acc", "+", n] ->
        Just (Add (read n), Nothing)
    ["acc", "=", n, "-", "acc"] ->
        Just (Subtract (read n), Nothing)
    ["acc", "=", "acc", "+", n, "if", "acc", cmp, m] ->
        Just (Add (read n), Just (condition cmp (read m)))
    ["acc", "=", n, "-", "acc", "if", "acc", cmp, m] ->
        Just (Subtract (read n), Just (condition cmp (read m)))
  where
    condition ">" n = Greater n
    condition "<" n = Less n
    condition _ _ = error "Invalid condition"

evaluateCondition :: Condition -> Int -> Bool
evaluateCondition (Greater n) acc = acc > n
evaluateCondition (Less n) acc = acc < n

executeInstruction :: Instruction -> Int -> Int
executeInstruction (Add n, Nothing) acc = acc + n
executeInstruction (Subtract n, Nothing) acc = n - acc
executeInstruction (Add n, Just condition) acc = if evaluateCondition condition acc then acc + n else acc
executeInstruction (Subtract n, Just condition) acc = if evaluateCondition condition acc then n - acc else acc

executeInstructions :: [Instruction] -> Int -> Int
executeInstructions [instruction] acc = executeInstruction instruction acc
executeInstructions (instr : instructions) acc =
    executeInstructions instructions (executeInstruction instr acc)

type Interval = (Int, Int)

validInterval :: Interval -> [Interval]
validInterval (lo, hi)
    | lo <= hi = [(lo, hi)]
    | otherwise = []

reverseInterval :: Operation -> Interval -> Interval
reverseInterval (Add n) (lo, hi) =
    (lo - n, hi - n)
reverseInterval (Subtract n) (lo, hi) =
    (n - hi, n - lo)

clipTrue :: Condition -> Interval -> [Interval]
clipTrue (Greater n) (lo, hi) =
    validInterval (max lo (n + 1), hi)
clipTrue (Less n) (lo, hi) =
    validInterval (lo, min hi (n - 1))

clipFalse (Greater n) (lo, hi) =
    validInterval (lo, min hi n)
clipFalse (Less n) (lo, hi) =
    validInterval (max lo n, hi)

reverseInstruction :: Instruction -> Interval -> [Interval]
reverseInstruction (operation, Nothing) interval =
    [reverseInterval operation interval]
reverseInstruction (operation, Just condition) interval =
    executed ++ skipped
  where
    executed =
        clipTrue
            condition
            (reverseInterval operation interval)

    skipped =
        clipFalse condition interval

mergeIntervals :: [Interval] -> [Interval]
mergeIntervals = merge . sort
  where
    merge [] = []
    merge [a] = [a]
    merge ((lo1, hi1) : (lo2, hi2) : rest)
        | lo2 <= hi1 + 1 =
            merge ((lo1, max hi1 hi2) : rest)
        | otherwise =
            (lo1, hi1) : merge ((lo2, hi2) : rest)

reverseInstructions :: [Instruction] -> [Interval] -> [Interval]
reverseInstructions [] intervals = intervals
reverseInstructions (instr : rest) intervals =
    reverseInstructions rest next
  where
    next =
        mergeIntervals $
            concatMap (reverseInstruction instr) intervals

countLocations :: [Interval] -> Int
countLocations intervals =
    sum [hi - lo + 1 | (lo, hi) <- intervals]

solvePart2 :: [Instruction] -> Int
solvePart2 instructions =
    countLocations $
        reverseInstructions
            (reverse instructions)
            [(2026, 2026)]

main :: IO ()
main = do
    contents <- readFile "inputs/11.txt"

    let instructions =
            catMaybes (map parseLine (lines contents))

    putStrLn "Part One:"
    print (executeInstructions instructions 2026)

    putStrLn "Part Two:"
    print (solvePart2 instructions)
