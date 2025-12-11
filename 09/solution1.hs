splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByComma = splitBy ','

getRectSize :: [Integer] -> [Integer] -> Integer
getRectSize [x1, y1] [x2, y2] = (abs(x2 - x1) + 1) * (abs(y2 - y1) + 1)

getMax :: [Integer] -> Integer
getMax [] = 0
getMax (x:xs) = max x (getMax xs)

movieTheater :: [[Integer]] -> Integer
movieTheater tiles = getMax rectSizes
    where rectSizes = [getRectSize tile1 tile2 | tile1 <- tiles, tile2 <- tiles, tile1 < tile2]

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ movieTheater $ map (map (read::String->Integer)) $ map splitByComma $ lines input