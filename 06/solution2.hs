isAllSpaces :: String -> Bool
isAllSpaces [] = True
isAllSpaces (firstChar:remainingChars) = firstChar == ' ' && isAllSpaces remainingChars

splitBySpaces :: [String] -> [[String]]
splitBySpaces input
    | null input = []
    | null remainingInput = [firstPart]
    | otherwise = firstPart : splitBySpaces (tail remainingInput)
    where (firstPart, remainingInput) = break isAllSpaces input

rotateLeft :: [[a]] -> [[a]]
rotateLeft ([]:_) = []
rotateLeft x = (map head x) : rotateLeft (map tail x)

solveProblem :: [String] -> Integer
solveProblem (numWithOperator:remainingNums)
    | operator == '+' = sum numbers
    | operator == '*' = product numbers
    where operator = last numWithOperator
          numbers =  map (read::String->Integer) $ (init numWithOperator) : remainingNums

trashCompactor :: [String] -> Integer
trashCompactor worksheet = sum $ map solveProblem problems
    where rotatedWorksheet = rotateLeft worksheet
          problems = splitBySpaces rotatedWorksheet

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ trashCompactor $ lines input