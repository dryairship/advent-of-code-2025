import Debug.Trace

p :: (Show a) => a -> a
p x = trace (show x) x

splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByComma = splitBy ','

sort :: (Ord a) => [a] -> [a]
sort [] = []
sort [x] = [x]
sort (first:remaining) = (sort lesser) ++ equal ++ (sort greater)
    where lesser = [x | x <- remaining, x < first]
          greater = [x | x <- remaining, x > first]
          equal = first : [x | x <- remaining, x == first]

dsuParent :: [Int] -> Int -> Int
dsuParent parentList x
    | (parentList !! x) == x = x
    | otherwise = dsuParent parentList (parentList !! x)

dsuJoin :: [Int] -> Int -> Int -> [Int]
dsuJoin parentList x y = beforeParY ++ [dsuParent parentList x] ++ afterParY
    where parY = dsuParent parentList y
          beforeParY = take parY parentList
          afterParY = drop (parY + 1) parentList

count :: (Eq a) => a -> [a] -> Int
count x xs = sum [1 | y <- xs, y == x]

firstIndexOfImpl :: (Eq a) => a -> [a] -> Int -> Int
firstIndexOfImpl _ [] _ = -1
firstIndexOfImpl itemToSearch (firstItem:remainingItems) posTillNow
    | itemToSearch == firstItem = posTillNow
    | otherwise = firstIndexOfImpl itemToSearch remainingItems (posTillNow+1)

firstIndexOf :: (Eq a) => a -> [a] -> Int
firstIndexOf itemToSearch listOfItems = firstIndexOfImpl itemToSearch listOfItems 0

distSquared :: [Integer] -> [Integer] -> Integer
distSquared [x1, y1, z1] [x2, y2, z2] = (x1 - x2)^2 + (y1 - y2)^2 + (z1 - z2)^2


playground :: [[Integer]] -> Integer
playground boxPositions = result
    where allPairsDistances = sort [(distSquared p1 p2, p1, p2) | p1 <- boxPositions, p2 <- boxPositions, p1 /= p2, p1 < p2]
          bestPairsToJoin = take 1000 [(p1, p2) | (_, p1, p2) <- allPairsDistances]
          initParentList = [0..(length boxPositions - 1)]
          finalParentList = foldl (\parentList (p1, p2) -> dsuJoin parentList (firstIndexOf p1 boxPositions) (firstIndexOf p2 boxPositions)) initParentList bestPairsToJoin
          flattenedParentList = [dsuParent finalParentList x | x <- initParentList]
          childrenCount = [count x flattenedParentList | x <- initParentList]
          top3CircuitSizes = take 3 $ reverse $ sort childrenCount
          result = product $ map toInteger top3CircuitSizes


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ playground $ map (map (read::String->Integer)) $ map splitByComma $ lines input