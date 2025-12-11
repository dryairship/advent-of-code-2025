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

setAllWhere :: [Int] -> Int -> Int -> [Int]
setAllWhere [] _ _ = []
setAllWhere (firstVal:remaining) oldValue newValue = newFirstVal : setAllWhere remaining oldValue newValue
    where newFirstVal = if firstVal == oldValue then newValue else firstVal

equalizeHeights :: [Int] -> Int -> Int -> [Int]
equalizeHeights heights x y
    | hX == hY = heights
    | hY < hX = equalizeHeights heights y x
    | otherwise = setAllWhere heights hY hX -- assumption = hX < hY => lower hY to hX
    where hX = heights !! x
          hY = heights !! y

distSquared :: [Integer] -> [Integer] -> Integer
distSquared [x1, y1, z1] [x2, y2, z2] = (x1 - x2)^2 + (y1 - y2)^2 + (z1 - z2)^2

areAllValuesZero = all (==0)

keepJoining :: [(Integer, (Int, Int))] -> [Int] -> (Int, Int)
keepJoining [] _ = error "Couldn't join everything"
keepJoining ((_, (p1, p2)):remainingItems) heights = if joinedEverything then (p1, p2) else keepJoining remainingItems newHeights
    where newHeights = equalizeHeights heights p1 p2
          joinedEverything = areAllValuesZero newHeights

playground :: [[Integer]] -> Integer
playground boxPositions = result
    where indexedBoxPositions = zip [0..] boxPositions
          allPairsDistances = sort [(distSquared p1 p2, (i1, i2)) | (i1, p1) <- indexedBoxPositions, (i2, p2) <- indexedBoxPositions, p1 /= p2, p1 < p2]
          initHeightList = [0..(length boxPositions - 1)]
          (lji1, lji2) = keepJoining allPairsDistances initHeightList
          (ljp1, ljp2) = (boxPositions !! lji1, boxPositions !! lji2)
          result = (ljp1!!0) * (ljp2!!0)


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ playground $ map (map (read::String->Integer)) $ map splitByComma $ lines input