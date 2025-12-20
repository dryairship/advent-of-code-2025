import Debug.Trace

data Shape = Shape [String] deriving Show
data Problem = Problem (Int, Int) [Int] deriving Show

splitBy :: Char -> String -> [String]
splitBy delimiter input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBy delimiter (tail remainingInput)
    where (firstPart, remainingInput) = break (==delimiter) input

splitByColon = splitBy ':'
splitByX = splitBy 'x'

splitByEmptyLinesImpl :: [String] -> [String] -> [[String]] -> [[String]]
splitByEmptyLinesImpl [] currAcc totalAcc = reverse $ (reverse currAcc):totalAcc
splitByEmptyLinesImpl (firstLine:remainingLines) currAcc totalAcc
    | firstLine == "" = splitByEmptyLinesImpl remainingLines [] ((reverse currAcc):totalAcc)
    | otherwise = splitByEmptyLinesImpl remainingLines (firstLine:currAcc) totalAcc

splitByEmptyLines :: [String] -> [[String]]
splitByEmptyLines input = splitByEmptyLinesImpl input [] []

parseProblem :: String -> Problem
parseProblem problem = Problem (width, height) counts
    where [shapeStr, countsStr] = splitByColon problem
          [width, height] = map read $ splitByX shapeStr
          counts = map read $ words countsStr

parseInput :: [String] -> ([Shape], [Problem])
parseInput input = (map Shape filteredShapes, map parseProblem problems)
    where splitInput = splitByEmptyLines input
          shapes = init splitInput
          filteredShapes = map tail shapes
          problems = last splitInput

areaOfShape :: Shape -> Int
areaOfShape (Shape shape) = foldl (\acc line -> acc + areaOfLine line) 0 shape
    where areaOfLine line = length $ filter (=='#') line

calcBoundingAreas :: Shape -> Int -> (Int, Int)
calcBoundingAreas (Shape shape) count = (minAreaNeeded, maxAreaNeeded)
    where minAreaNeeded = count * areaOfShape (Shape shape)
          maxAreaNeeded = 9 * count

calcProblemArea :: Problem -> Int
calcProblemArea (Problem (width, height) _) = width * height

calcShapeBoundFromProblem :: Problem -> [Shape] -> (Int, Int)
calcShapeBoundFromProblem problem shapes = pp
    where Problem (width, height) counts = problem
          shapesWithCounts = zip shapes counts
          boundingAreas = map (\(shape, count) -> calcBoundingAreas shape count) shapesWithCounts
          totalBoundingAreas = foldl (\(accMin, accMax) (minArea, maxArea) -> (accMin + minArea, accMax + maxArea)) (0, 0) boundingAreas
          pp = trace (show problem ++ " needs areas " ++ show boundingAreas ++ " for a total of " ++ show totalBoundingAreas ++ " and has area " ++ show (calcProblemArea problem)) totalBoundingAreas



christmasTreeFarm :: ([Shape], [Problem]) -> Int
christmasTreeFarm (shapes, problems) = length result
    where problemsWithShapeBounds = [(problem, calcShapeBoundFromProblem problem shapes) | problem <- problems]
          isEasyFit (problem, (minArea, maxArea)) = maxArea <= calcProblemArea problem
          isEasyUnfit (problem, (minArea, maxArea)) = minArea > calcProblemArea problem
          easyFits = filter isEasyFit problemsWithShapeBounds
          easyUnfits = filter isEasyUnfit problemsWithShapeBounds
          neither f1 f2 x = not (f1 x || f2 x)
          inBetween = filter (neither isEasyFit isEasyUnfit) problemsWithShapeBounds
          result = trace ("Num easyFits: " ++ show (length easyFits) ++ "\nNum easyUnfits: " ++ show (length easyUnfits) ++ "\nNum inBetween: " ++ show (length inBetween)) easyFits

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ christmasTreeFarm $ parseInput $ lines input