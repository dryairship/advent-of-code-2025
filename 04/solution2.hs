isRoll :: [[Char]] -> (Int, Int) -> Bool
isRoll grid (x, y) = (grid !! x !! y) == '@'

isRemovable :: [[Char]] -> (Int, Int) -> Bool
isRemovable grid (x, y) = (isRoll grid (x, y)) && countOfNeighbouringRolls < 4
    where gridHeight = length grid
          gridWidth = length $ head grid
          neighbouringPositions = [(i, j) | i <- [x-1, x, x+1], j <- [y-1, y, y+1], i >= 0, j >= 0, i < gridHeight, j < gridWidth, not (i == x && y == j)]
          areNeighboursRolls = map (isRoll grid) neighbouringPositions
          countOfNeighbouringRolls = sum [1 | x <- areNeighboursRolls, x]

removeRollsFromRow :: [Char] -> [Bool] -> [Char]
removeRollsFromRow row areRemovable = [if removed then '.' else c | (c, removed) <- zip row areRemovable]

removeRollsFromGrid :: [[Char]] -> [Bool] -> [[Char]]
removeRollsFromGrid [] _ = []
removeRollsFromGrid (headRow:remainingGrid) areRemovable = newRow : (removeRollsFromGrid remainingGrid remainingAreRemovable)
    where gridWidth = length headRow
          newRow = removeRollsFromRow headRow (take gridWidth areRemovable)
          remainingAreRemovable = drop gridWidth areRemovable

removeRolls :: [[Char]] -> ([[Char]], Int)
removeRolls grid = (newGrid, numRemovable)
    where gridHeight = length grid
          gridWidth = length $ head grid
          allPositions = [(x, y) | x <- [0..(gridHeight-1)], y <- [0..(gridWidth-1)]]
          areRemovable = map (isRemovable grid) allPositions
          numRemovable = sum [1 | x <- areRemovable, x]
          newGrid = removeRollsFromGrid grid areRemovable

printingDepartmentImpl :: [[Char]] -> Int -> Int
printingDepartmentImpl grid numRemoved
    | numRemoved == 0 = 0
    | otherwise = newNumRemoved + (printingDepartmentImpl newGrid newNumRemoved)
    where (newGrid, newNumRemoved) = removeRolls grid

printingDepartment :: [[Char]] -> Int
printingDepartment grid = printingDepartmentImpl grid (-1)

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ printingDepartment $ lines input