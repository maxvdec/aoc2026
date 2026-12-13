import Data.List (find, nub, transpose)
import Data.List.Split (chunksOf)
import Data.Maybe (fromMaybe)

-- Barcodes are an ordered list of: r, o, y, g, b, v
-- When is indetermined ? is used
-- If we give the machine a pattern consisting of n letters, it will repeat the letters and we want to land it correctly

data BarcodeElement = Red | Orange | Yellow | Green | Blue | Violet | Unknown
    deriving (Eq, Show)

barcodeFromString :: String -> [BarcodeElement]
barcodeFromString str =
    map (charToBarcode) str
  where
    charToBarcode c =
        case c of
            'r' -> Red
            'o' -> Orange
            'y' -> Yellow
            'g' -> Green
            'b' -> Blue
            'v' -> Violet
            '?' -> Unknown
            b -> error ("Unexpected character found in source " ++ show b)

patternCost :: [BarcodeElement] -> Int
patternCost = length

elementMatches :: BarcodeElement -> BarcodeElement -> Bool
elementMatches patternElement Unknown = True
elementMatches Unknown source = False
elementMatches patternElement source = patternElement == source

matchesPattern :: [BarcodeElement] -> [BarcodeElement] -> Bool
matchesPattern barcode pat =
    let
        individualMatches = zipWith (elementMatches) (cycle pat) barcode
     in
        all (== True) individualMatches

columnsOf :: Int -> [a] -> [[a]]
columnsOf n = transpose . chunksOf n

isValidPatternLength :: [BarcodeElement] -> Int -> Bool
isValidPatternLength barcode n =
    let columns = columnsOf n barcode
        eliminateUnknowns = map (filter (/= Unknown)) columns
        uniques = map nub eliminateUnknowns
     in all (\x -> length x <= 1) uniques

minimumPatternLength :: [BarcodeElement] -> Int
minimumPatternLength pattern =
    let maximumLength = length pattern
        pairsOfValues = [(n, isValidPatternLength pattern n) | n <- [1 .. maximumLength]]
     in fst (fromMaybe (0, False) (find (\x -> snd x == True) pairsOfValues))

main :: IO ()
main = do
    contents <- readFile "inputs/4.txt"
    let contentsWithoutNewline = filter (/= '\n') contents
    print contentsWithoutNewline
    let differentBarcodes = map barcodeFromString [contentsWithoutNewline]
    let minimumForEach = map minimumPatternLength differentBarcodes
    let result = sum minimumForEach
    print result