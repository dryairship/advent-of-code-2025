data AdjList = AdjList String [String] deriving (Show, Eq, Ord)
data AdjMap = AdjMap [AdjList] Int deriving Show

splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByColon = splitBy ':'

sort :: (Ord a) => [a] -> [a]
sort [] = []
sort [x] = [x]
sort (first:remaining) = (sort lesser) ++ equal ++ (sort greater)
    where lesser = [x | x <- remaining, x < first]
          greater = [x | x <- remaining, x > first]
          equal = first : [x | x <- remaining, x == first]

parseInput :: [String] -> AdjMap
parseInput input =  adjMap
    where inputSplitByColon = map splitByColon input
          sources = map head inputSplitByColon
          destinations = map last inputSplitByColon
          splitDestinations = map words destinations
          adjList = zipWith AdjList sources splitDestinations
          adjMap = AdjMap (sort adjList) (length adjList)

binSearchInMap :: AdjMap -> String -> Int -> Int -> [String]
binSearchInMap adjMap nodeToFind low high
    | high < low = []
    | nodeAtMid == nodeToFind = edgesAtMid
    | nodeAtMid < nodeToFind = binSearchInMap adjMap nodeToFind (mid + 1) high
    | nodeAtMid > nodeToFind = binSearchInMap adjMap nodeToFind low (mid - 1)
    | otherwise = error "This should not happen"
    where AdjMap edges numNodes = adjMap
          mid = (low + high) `div` 2
          AdjList nodeAtMid edgesAtMid = edges !! mid

edgesFrom :: AdjMap -> String -> [String]
edgesFrom adjMap source = binSearchInMap adjMap source 0 numNodes
    where AdjMap edges numNodes = adjMap


findNumPaths :: AdjMap -> String -> Int
findNumPaths _ "out" = 1
findNumPaths adjMap source = foldl (\acc edge -> acc + findNumPaths adjMap edge) 0 edgesFromSource
    where edgesFromSource = edgesFrom adjMap source

reactor :: AdjMap -> Int
reactor adjMap = findNumPaths adjMap "you"

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ reactor $ parseInput $ lines input