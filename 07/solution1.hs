firstIndexOfImpl :: Char -> String -> Int -> Int
firstIndexOfImpl _ [] _ = -1
firstIndexOfImpl charToSearch (firstChar:remainingStr) posTillNow
    | charToSearch == firstChar = posTillNow
    | otherwise = firstIndexOfImpl charToSearch remainingStr (posTillNow+1)

firstIndexOf :: Char -> String -> Int
firstIndexOf charToSearch str = firstIndexOfImpl charToSearch str 0

removeDupes :: Eq a => [a] -> [a]
removeDupes [] = []
removeDupes (x:xs) = x : removeDupes (filter (\y -> y /= x) xs)

spliBeams :: (Int, [Int]) -> String -> (Int, [Int])
spliBeams (numSplitsTillNow, beamPositions) manifoldRow = (numSplitsTillNow + newNumSplits, newBeamPositions)
    where beamsThatWillSplit = [ x | x <- beamPositions, (manifoldRow !! x) == '^' ]
          newNumSplits = length beamsThatWillSplit
          newSplitBeamPositions = concat $ map (\x -> [x-1, x+1]) beamsThatWillSplit
          filteredNewSplitBeams = filter (\x -> x >= 0 && x < length manifoldRow) newSplitBeamPositions
          newTotalBeamPositions = filteredNewSplitBeams ++ (filter (\x -> x `notElem` beamsThatWillSplit) beamPositions)
          newBeamPositions = removeDupes newTotalBeamPositions

laboratories :: [String] -> Int
laboratories lines = fst $ foldl spliBeams (0, [startingBeamPosition]) remainingManifold
    where (firstLine:remainingManifold) = lines
          startingBeamPosition = firstIndexOf 'S' firstLine


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ laboratories $ lines input