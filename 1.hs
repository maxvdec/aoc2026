import Data.List
import Data.Ord

-- Given a list of [Int], we want the multiplication of a * b * c, where a, b and c are the times the
-- most common number appears in the list

eliminate_repeats :: [Int] -> [Int] -> [Int]
eliminate_repeats [] uniques = uniques
eliminate_repeats (x : xs) uniques =
    if elem x uniques
        then
            eliminate_repeats xs uniques
        else
            eliminate_repeats xs (uniques ++ [x])

count_elements :: Int -> [Int] -> Int -> Int
count_elements element [] count = count
count_elements element (x : xs) count =
    if x == element
        then
            count_elements element xs (count + 1)
        else
            count_elements element xs count

match_elements_with_times :: [Int] -> [Int] -> [(Int, Int)] -> [(Int, Int)]
match_elements_with_times [] _ parsed = parsed
match_elements_with_times (current : next) list parsed =
    let count = count_elements current list 0
     in match_elements_with_times next list (parsed ++ [(current, count)])

topThree :: [(Int, Int)] -> [(Int, Int)]
topThree xs = take 3 (sortOn (Down . snd) xs)

puzzle :: [Int] -> Int
puzzle input =
    let individual = eliminate_repeats input []
        times = match_elements_with_times individual input []
        top = topThree times
     in product (map fst top)

parse :: String -> [Int]
parse = map read . lines

main :: IO ()
main = do
    contents <- readFile "inputs/1.txt"
    let numbers = parse contents
    let solution = puzzle numbers
    print solution