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

main :: IO ()
main = do
    let result = findPassword "qkftmdcw" 1485 16 1
    print result