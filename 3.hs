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
    [(offset initialPosition (dx, dy), makesSquare initialPosition (dx, dy)) | dx <- [1 .. maxOffset], dy <- [0 .. maxOffset]]
  where
    offset (x, y) (dx, dy) = (x + dx, y + dy)
    makesSquare (x, y) (dx, dy) =
        isTree (x, y)
            && isTree (x + dx, y + dy)
            && isTree (x - dy, y + dx)
            && isTree (x + dx - dy, y + dy + dx)
    isTree (x, y) =
        x >= 0
            && x < length parcel
            && y >= 0
            && y < length (parcel !! x)
            && (parcel !! x) !! y == Tree

numberOfSquaresForCoordinate :: [[Parcel]] -> (Int, Int) -> Int
numberOfSquaresForCoordinate parcel samplePos
    | (parcel !! fst samplePos) !! snd samplePos == Ground = 0
    | otherwise =
        let maxX = length parcel - (fst samplePos) - 1
            maxY = length parcel - (snd samplePos) - 1
            maxOffset = length parcel - 1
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