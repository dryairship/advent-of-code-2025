transpose :: [[a]] -> [[a]]
transpose ([]:_) = []
transpose x = (map head x) : transpose (map tail x)

solveProblem :: String -> [Integer] -> Integer
solveProblem "+" items = sum items
solveProblem "*" items = product items

trashCompactor :: [[String]] -> Integer
trashCompactor [] = 0
trashCompactor (firstProblem:remainingProblems) = solutionOfFirstProblem + (trashCompactor remainingProblems)
    where solutionOfFirstProblem = solveProblem (head firstProblem) (map (read::String->Integer) $ tail firstProblem)

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ trashCompactor $ map reverse $ transpose $ map words $ lines input