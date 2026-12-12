import Debug.Trace (trace)

-- We have a grid, and in that grid we need to find where trees (#) and ground (.) live

data Parcel = Tree | Ground
    deriving (Eq)

parcelFromCharacter :: Char -> Parcel
parcelFromCharacter c = case c of
    '#' -> Tree
    '.' -> Ground
    _ -> error "Not a valid input"

parseFile :: String -> [[Parcel]]
parseFile str = map (\line -> map parcelFromCharacter line) (lines str)

-- Square means that if we find a # in position (x, y) then another must be found at (x + n) (y + n), (x + n, y) and (x, y + n)
squaresForCoord :: [[Parcel]] -> (Int, Int) -> Int -> [((Int, Int), Bool)]
squaresForCoord parcel initialPosition maxOffset =
    [(offset initialPosition n, makesSquare initialPosition n) | n <- [1 .. maxOffset]]
  where
    offset (x, y) n = (x + n, y + n)
    makesSquare (x, y) n = isTree (x, y) && isTree (x + n, y) && isTree (x, y + n) && isTree (x + n, y + n)
    isTree (x, y) = ((parcel !! x) !! y) == Tree

numberOfSquaresForCoordinate :: [[Parcel]] -> (Int, Int) -> Int
numberOfSquaresForCoordinate parcel samplePos
    | (parcel !! fst samplePos) !! snd samplePos == Ground = 0
    | otherwise =
        let maxX = length parcel - (fst samplePos) - 1
            maxY = length parcel - (snd samplePos) - 1
            maxOffset = min maxX maxY
            checkedSquares = squaresForCoord parcel samplePos maxOffset
            areSquares = filter snd checkedSquares
         in length areSquares

squaresInParcel :: [[Parcel]] -> Int
squaresInParcel parcel =
    let squaresPerCoordinate =
            [ numberOfSquaresForCoordinate parcel (x, y)
            | x <- [0 .. length parcel - 1]
            , y <- [0 .. length (parcel !! x) - 1]
            ]
     in sum squaresPerCoordinate

main :: IO ()
main = do
    contents <- readFile "inputs/3.txt"
    let parcel = parseFile contents
    let squares = squaresInParcel parcel
    print squares