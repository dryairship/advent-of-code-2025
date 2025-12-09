add :: Int -> Integer -> [Integer] -> [Integer]
add i val xs = (take i xs) ++ [(xs !! i) + val] ++ (drop (i+1) xs)

splitBeams :: [Integer] -> String -> [Integer]
splitBeams beamPositionsMap manifoldRow = newBeamPositionsMap
    where beamsThatWillSplit = [ (i, numBeams) | (i, numBeams) <- (zip [0..] beamPositionsMap), (manifoldRow !! i) == '^', numBeams > 0 ]
          newSplitBeamPositions = concat $ map (\(i, numBeams) -> [(i-1, numBeams), (i+1, numBeams)]) beamsThatWillSplit
          filteredNewSplitBeams = filter (\(i, numBeams) -> i >= 0 && i < length manifoldRow) newSplitBeamPositions
          beamPositionsMapWithSplitBeamsRemoved = foldl (\acc (i, numBeams) -> add i (-numBeams) acc) beamPositionsMap beamsThatWillSplit
          newBeamPositionsMap = foldl (\acc (i, numBeams) -> add i numBeams acc) beamPositionsMapWithSplitBeamsRemoved filteredNewSplitBeams

laboratories :: [String] -> Integer
laboratories lines = sum $ foldl splitBeams startingBeamPositionsMap remainingManifold
    where (firstLine:remainingManifold) = lines
          startingBeamPositionsMap = [ if x == 'S' then 1 else 0 | x <- firstLine]


main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ laboratories $ lines input