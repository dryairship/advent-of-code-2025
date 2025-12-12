-- This is not the correct solution for a general input
 -- This solution is based on the visual analysis of the input data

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

getRectSize :: [Integer] -> [Integer] -> Integer
getRectSize [x1, y1] [x2, y2] = (abs(x2 - x1) + 1) * (abs(y2 - y1) + 1)

getLineSegments :: [[Integer]] -> [(Char, Integer, Integer, Integer)]
getLineSegments [] = []
getLineSegments (_:[]) = []
getLineSegments (p1:p2:remainingPoints) = (lineType, common, otherPoint1, otherPoint2) : getLineSegments (p2:remainingPoints)
    where [x1, y1] = p1
          [x2, y2] = p2
          lineType = if x1 == x2 then 'x' else 'y'
          common = if lineType == 'x' then x1 else y1
          [otherPoint1, otherPoint2] = if lineType == 'x' then [y1, y2] else [x1, x2]

isLineSegmentInRect :: ([Integer], [Integer]) -> (Char, Integer, Integer, Integer) -> Bool
isLineSegmentInRect ([x1, y1], [x2, y2]) (lineType, common, otherPoint1, otherPoint2)
    | lineType == 'x' = sx1 < common && common < sx2 && sop2 > sy1 && sop1 < sy2
    | lineType == 'y' = sy1 < common && common < sy2 && sop2 > sx1 && sop1 < sx2
    where [sx1, sx2] = sort [x1, x2]
          [sy1, sy2] = sort [y1, y2]
          [sop1, sop2] = sort [otherPoint1, otherPoint2]

firstWhere :: (a -> Bool) -> [a] -> a
firstWhere _ [] = error "Can't find anything"
firstWhere f (x:xs) = if f x then x else firstWhere f xs

isRectValid :: [(Char, Integer, Integer, Integer)] -> ([Integer], [Integer]) -> Bool
isRectValid lineSegments rect = not $ any (isLineSegmentInRect rect) lineSegments

movieTheater :: [[Integer]] -> Integer
movieTheater tiles = getRectSize p1 p2
    where rectSizes = [(getRectSize tile1 tile2, tile1, tile2) | tile1 <- tiles, tile2 <- tiles, tile1 < tile2]
          sortedRectSizes = reverse $ sort rectSizes
          lineSegments = getLineSegments (tiles ++ [tiles!!0])
          (p1, p2) = firstWhere (isRectValid lineSegments) [(p1, p2) | (_, p1, p2) <- sortedRectSizes] 

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ movieTheater $ map (map (read::String->Integer)) $ map splitByComma $ lines input