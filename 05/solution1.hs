import Debug.Trace

splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByDash = splitBy '-'

isInRange :: Integer -> (Integer, Integer) -> Bool
isInRange itemToFind (rangeBegin, rangeEnd) = itemToFind >= rangeBegin && itemToFind <= rangeEnd

isInAnyRange :: [(Integer, Integer)] -> Integer -> Bool
isInAnyRange ranges itemToFind = any (isInRange itemToFind) ranges

cafeteriaImpl :: [(Integer, Integer)] -> [Integer] -> Int
cafeteriaImpl _ [] = 0
cafeteriaImpl freshRanges (firstIngredient:remainingIngredients) = resultForFirst + resultForRemaining
    where resultForFirst = if (isInAnyRange freshRanges firstIngredient) then 1 else 0
          resultForRemaining = cafeteriaImpl freshRanges remainingIngredients

cafeteria :: [String] -> Int
cafeteria input = cafeteriaImpl freshRanges ingredientsToCheck
    where (freshRangesStr, (blank:ingredientsToCheckStr)) = break null input
          freshRangesStrPairs = map splitByDash freshRangesStr
          freshRanges = [(read x :: Integer, read y :: Integer) | [x, y] <- freshRangesStrPairs]
          ingredientsToCheck = map (read::String->Integer) ingredientsToCheckStr


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ cafeteria $ lines input