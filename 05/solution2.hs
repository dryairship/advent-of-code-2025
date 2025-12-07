splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByDash = splitBy '-'

sort :: (Ord a) => [a] -> [a]
sort [] = []
sort [x] = [x]
sort (first:remaining) = (sort lesser) ++ equal ++ (sort greater)
    where lesser = [x | x <- remaining, x < first]
          greater = [x | x <- remaining, x > first]
          equal = first : [x | x <- remaining, x == first]


cafeteriaImpl :: Integer -> Integer -> [(Integer, Integer)] -> Integer
cafeteriaImpl _ currentTotal [] = currentTotal
cafeteriaImpl currentRangeEnd currentTotal (nextRange:remainingRanges)
    | currentRangeEnd >= nextRangeEnd = cafeteriaImpl currentRangeEnd currentTotal remainingRanges -- completely within
    | currentRangeEnd < nextRangeBegin = cafeteriaImpl nextRangeEnd (currentTotal + nextRangeEnd - nextRangeBegin + 1) remainingRanges -- completely outside
    | otherwise = cafeteriaImpl nextRangeEnd (currentTotal + nextRangeEnd - currentRangeEnd) remainingRanges -- overlap
    where (nextRangeBegin, nextRangeEnd) = nextRange

cafeteria :: [String] -> Integer
cafeteria input = cafeteriaImpl (-1) 0 sortedRanges
    where (freshRangesStr, _) = break null input
          freshRangesStrPairs = map splitByDash freshRangesStr
          freshRanges = [(read x :: Integer, read y :: Integer) | [x, y] <- freshRangesStrPairs]
          sortedRanges = sort freshRanges


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ cafeteria $ lines input