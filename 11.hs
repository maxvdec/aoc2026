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

executeInstruction :: Instruction -> Int -> Int
executeInstruction (Add n, Nothing) acc = acc + n
executeInstruction (Subtract n, Nothing) acc = n - acc
executeInstruction (Add n, Just condition) acc = case condition of
    Greater a -> if acc > a then acc + n else acc
    Less a -> if acc < a then acc + n else acc
executeInstruction (Subtract n, Just condition) acc = case condition of
    Greater a -> if acc > a then n - acc else acc
    Less a -> if acc < a then n - acc else acc

executeInstructions :: [Instruction] -> Int -> Int
executeInstructions [instruction] acc = executeInstruction instruction acc
executeInstructions (instr : instructions) acc =
    executeInstructions instructions (executeInstruction instr acc)

main :: IO ()
main = do
    contents <- readFile "inputs/11.txt"
    let instructions = catMaybes (map parseLine (lines contents))
    let result = executeInstructions instructions 2026
    print result