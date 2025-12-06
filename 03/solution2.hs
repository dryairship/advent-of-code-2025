digitValue :: Char -> Integer
digitValue charDigit = toInteger $ (fromEnum charDigit) - (fromEnum '0')

firstIndexOfImpl :: Char -> String -> Int -> Int
firstIndexOfImpl _ [] _ = -1
firstIndexOfImpl charToSearch (firstChar:remainingStr) posTillNow
    | charToSearch == firstChar = posTillNow
    | otherwise = firstIndexOfImpl charToSearch remainingStr (posTillNow+1)

firstIndexOf :: Char -> String -> Int
firstIndexOf charToSearch str = firstIndexOfImpl charToSearch str 0

biggestDigit :: String -> Char
biggestDigit [] = '\0'
biggestDigit (firstDigit:remainingDigits) = max firstDigit (biggestDigit remainingDigits)

biggestNDigits :: Int -> String -> String
biggestNDigits numDigits digits
    | numDigits == 0 = ""
    | (length digits) < numDigits = error "Cannot extract a string of " ++ show numDigits ++ " characters from " ++ digits
    | otherwise = bestDigit : (biggestNDigits (numDigits - 1) remainingStr)
    where searchableRange = (length digits) - numDigits + 1
          searchString = take searchableRange digits
          bestDigit = biggestDigit searchString
          bestDigitPos = firstIndexOf bestDigit searchString
          remainingStr = drop (bestDigitPos+1) digits

biggest12Digits = biggestNDigits 12

lobby :: [String] -> Integer
lobby lines = sum $ map read $ map biggest12Digits lines

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ lobby $ lines input