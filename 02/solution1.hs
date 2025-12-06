splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByComma = splitBy ','
splitByDash = splitBy '-'

isInvalid :: Integer -> Bool
isInvalid inputNum = firstHalf == secondHalf
    where inputStr = show inputNum
          strLen = length inputStr
          halfLen = strLen `div` 2
          pow10 = 10 ^ halfLen
          firstHalf = inputNum `div` pow10
          secondHalf = inputNum `mod` pow10

countInvalidSum :: Integer -> Integer -> Integer
countInvalidSum a b = sum [x | x <- [a..b], isInvalid x]

giftShopImpl :: String -> Integer
giftShopImpl rangeStr = countInvalidSum start end
    where [startStr, endStr] = splitByDash rangeStr
          start = read startStr :: Integer
          end = read endStr :: Integer

giftShop :: String -> Integer
giftShop allRangesStr = sum $ map giftShopImpl rangesList
    where rangesList = splitByComma allRangesStr

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ giftShop $ input