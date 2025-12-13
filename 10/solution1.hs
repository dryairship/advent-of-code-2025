import Debug.Trace

p :: (Show a) => a -> a
p x = trace (show x) x

data Machine = Machine Int [Int] [Int] deriving Show

xor :: Int -> Int -> Int
xor 0 x = x
xor x 0 = x
xor x y = ((x + y) `mod` 2) + 2 * (xor (x `div` 2) (y `div` 2))

xorAll :: [Int] -> Int
xorAll [] = 0
xorAll (x:xs) = xor x (xorAll xs)

splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByComma = splitBy ','
splitBySpace = splitBy ' '

numFromBits :: [Int] -> Int
numFromBits [] = 0
numFromBits (x:xs) = (2^x) + numFromBits xs

readIndicator :: String -> Int
readIndicator indicatorStr = numFromBits [i | (i, x) <- zip [0..] filteredIndicatorStr, x == '#']
    where filteredIndicatorStr = tail $ init indicatorStr

readButtons :: String -> Int
readButtons buttonsStr = numFromBits buttonIndices
    where filteredButtonsStr = tail $ init buttonsStr
          buttonIndices = map read $ splitByComma filteredButtonsStr

readJoltages :: String -> [Int]
readJoltages joltagesStr = map read $ splitByComma filteredJoltagesStr
    where filteredJoltagesStr = tail $ init joltagesStr

parseInput :: [String] -> [Machine]
parseInput [] = []
parseInput (firstLine:remainingLines) = Machine requiredIndicator buttons joltages : parseInput remainingLines
    where inputs = splitBySpace firstLine
          indicatorStr = head inputs
          joltageStr = last inputs
          buttonsList = tail $ init inputs
          requiredIndicator = readIndicator indicatorStr
          buttons = map readButtons buttonsList
          joltages = readJoltages joltageStr

combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations n (x:xs) = map (x:) (combinations (n-1) xs) ++ combinations n xs

firstWhere :: (a -> Bool) -> [a] -> a
firstWhere _ [] = error "Can't find anything"
firstWhere f (x:xs) = if f x then x else firstWhere f xs

factoryImpl :: Machine -> Int
factoryImpl (Machine requiredIndicator buttons _) = length $ fst $ firstWhere (\(x, y) -> y == requiredIndicator) pairedCombinations
    where allCombinations = concat [combinations i buttons | i <- [1..length buttons]]
          resultsOfCombinations = map xorAll allCombinations
          pairedCombinations = zip allCombinations resultsOfCombinations

factory :: [Machine] -> Int
factory machines = sum $ map factoryImpl machines

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ factory $ parseInput $ lines input