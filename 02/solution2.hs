splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByComma = splitBy ','
splitByDash = splitBy '-'

inputIsNCharsRepeating :: String -> Int -> Bool
inputIsNCharsRepeating inputStr numChars = inputStr == builtUpStr
    where supposedlyRepeatingChars = take numChars inputStr
          numTimesToRepeat = (length inputStr) `div` numChars
          builtUpStr = concat $ take numTimesToRepeat $ repeat supposedlyRepeatingChars

isInvalid :: Integer -> Bool
isInvalid inputNum = any (inputIsNCharsRepeating inputStr) [1..halfLen]
    where inputStr = show inputNum
          strLen = length inputStr
          halfLen = strLen `div` 2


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