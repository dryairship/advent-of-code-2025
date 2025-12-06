
digitValue :: Char -> Int
digitValue charDigit = (fromEnum charDigit) - (fromEnum '0')

biggestDigit :: String -> Int
biggestDigit [] = 0
biggestDigit (firstDigit:remainingDigits) = max (digitValue firstDigit) (biggestDigit remainingDigits)

biggestTwoDigits :: String -> Int
biggestTwoDigits [] = 0
biggestTwoDigits [x] = 0
biggestTwoDigits (firstDigit:remainingDigits) = max ((digitValue firstDigit) * 10 + (biggestDigit remainingDigits)) (biggestTwoDigits remainingDigits)

lobby :: [String] -> Int
lobby lines = sum $ map biggestTwoDigits lines

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ lobby $ lines input