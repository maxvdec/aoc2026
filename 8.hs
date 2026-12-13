-- FOR EACH STEP n, select the nth letter and from that n letters, then reverse them and append them to the end

executeStep :: String -> Int -> String
executeStep current n =
    let startString = drop (n - 1) current
        chain = take n startString
     in current ++ (reverse chain)

findPassword :: String -> Int -> Int -> Int -> String
findPassword stepStr start finalLength step =
    if (length stepStr) < (start + finalLength)
        then
            findPassword (executeStep stepStr step) start finalLength (step + 1)
        else
            take finalLength (drop (start - 1) stepStr)

lengthAfter :: Integer -> Integer -> Integer
lengthAfter initialLength n =
    initialLength + n * (n + 1) `div` 2

findStep :: Integer -> Integer -> Integer
findStep initialLength index =
    search 0 (index + 1)
  where
    search low high
        | low >= high = low
        | lengthAfter initialLength mid > index =
            search low mid
        | otherwise =
            search (mid + 1) high
      where
        mid = (low + high) `div` 2

characterAt :: String -> Integer -> Char
characterAt original index
    | index < initialLength =
        original !! fromIntegral index
    | otherwise =
        let n = findStep initialLength index
            previousLength = lengthAfter initialLength (n - 1)
            offset = index - previousLength
            sourceIndex = 2 * n - 2 - offset
         in characterAt original sourceIndex
  where
    initialLength = fromIntegral (length original)

findPassword2 :: String -> Int -> Int -> Int -> String
findPassword2 stepStr start finalLength step =
    if (length stepStr) < (start + finalLength)
        then
            findPassword2 (executeStep stepStr step) start finalLength (step + 1)
        else
            take finalLength (drop (start - 1) stepStr)

main :: IO ()
main = do
    let result = findPassword2 "qkftmdcw" (1485 + 100000000000000) 16 1
    print result