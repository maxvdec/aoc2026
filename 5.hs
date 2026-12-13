import Control.Monad (replicateM)
import Data.List (delete, nub, permutations)
import Data.List.Split (split, splitOn)
import Data.Maybe (catMaybes)
import Debug.Trace (trace)
import Numeric (showOct)

-- Buttons in a microwave
-- [A] -> Appends A to the value
-- [*A] -> Multiplies the value by A
-- [/A] -> Divides the value by A
-- [A->B] -> Replaces all instances of A by B
-- [oct] -> Transforms the number to octal
-- [bksp] -> Removes the rightmost digit

data Operation = Append Int | Multiply Int | Divide Int | Replace Int Int | Octal | RemoveRightmost
    deriving (Eq, Show)

replace :: String -> Char -> Char -> String
replace str a b = map (\x -> if x == a then b else x) str

contains :: String -> Char -> Bool
contains str c = any (== c) str

executeOperation :: Int -> Operation -> Int
executeOperation n (Append a) = (n * 10) + a
executeOperation n (Multiply a) = n * a
executeOperation n (Divide a) = n `div` a
executeOperation n (Replace a b) =
    let numberStr = show n
        replaced = replace numberStr ((show a) !! 0) ((show b) !! 0)
     in read replaced
executeOperation n (Octal) = read (showOct n "")
executeOperation n RemoveRightmost = n `div` 10

parseToOperation :: String -> Maybe Operation
parseToOperation str
    | (head str /= '[') || (last str /= ']') = Nothing
    | otherwise =
        let contents = (init . drop 1) str
         in case contents of
                [n] -> Just (Append (read [n]))
                ['*', n] -> Just (Multiply (read [n]))
                ['/', n] -> Just (Divide (read [n]))
                [a, '-', '>', b] -> Just (Replace (read [a]) (read [b]))
                "oct" -> Just Octal
                "bksp" -> Just RemoveRightmost

removeOperationMaybes :: [Maybe Operation] -> [Operation]
removeOperationMaybes = catMaybes

executeOperations :: [[Operation]] -> [Int]
executeOperations operations =
    map (executeFullOperation 0) operations
  where
    executeFullOperation :: Int -> [Operation] -> Int
    executeFullOperation n [] = n
    executeFullOperation n (op : ops) =
        executeFullOperation (executeOperation n op) ops

findAllOperations :: [Operation] -> [Int]
findAllOperations possibilities =
    -- We can actually ignore the possibility of not touching anything because it does not contribute
    let variants = concatMap (\n -> replicateM n possibilities) [0 .. 3]
     in executeOperations (trace ("PERMUTATIONS: " ++ show variants) variants)

solve :: [Operation] -> Int
solve ops =
    let possibilities = findAllOperations ops
        filterEqual = nub possibilities
     in sum filterEqual

main :: IO ()
main = do
    contents <- readFile "inputs/5.txt"
    let splitted = splitOn " " contents
    let validOperations = catMaybes (map parseToOperation splitted)
    let solution = solve validOperations
    print validOperations
    print solution