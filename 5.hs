import Control.Monad (replicateM)
import Data.List (delete, nub, permutations)
import Data.List.Split (split, splitOn)
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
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
    let variants = permutations possibilities
     in executeOperations (trace ("PERMUTATIONS: " ++ show variants) variants)

solve :: [Operation] -> Int
solve ops =
    let possibilities = findAllOperations ops
        filterEqual = nub possibilities
     in sum filterEqual

-- Find all the possible outcomes for a number
allPossibleOutcomes :: [Operation] -> Int -> [Int]
allPossibleOutcomes op n = map (executeOperation n) op

-- From a list of operations and a set of discovered numbers and a explorable number, return a set of newly discovered numbers
discoverNumbers :: [Operation] -> Set Int -> Int -> Set Int
discoverNumbers ops discovered n =
    let allNumbers = allPossibleOutcomes ops n
        notHigher = filter (<= 9999) allNumbers
        newSet = Set.union discovered (Set.fromList notHigher)
     in Set.difference newSet discovered

discoverAllNumbers :: [Operation] -> Set Int -> Set Int -> Set Int
discoverAllNumbers ops discovered explorable =
    let explorableList = Set.toList explorable
        newNumbers = map (discoverNumbers ops discovered) explorableList
        combinedNew = Set.unions newNumbers
     in if Set.null combinedNew
            then discovered
            else
                discoverAllNumbers ops (Set.union discovered combinedNew) combinedNew

solve2 :: [Operation] -> Int
solve2 ops =
    let allCombinations = discoverAllNumbers ops (Set.singleton 0) (Set.singleton 0)
     in sum (Set.toList allCombinations)

main :: IO ()
main = do
    contents <- readFile "inputs/5.txt"
    let splitted = splitOn " " contents
    let validOperations = catMaybes (map parseToOperation splitted)
    let solution = solve2 validOperations
    print validOperations
    print solution