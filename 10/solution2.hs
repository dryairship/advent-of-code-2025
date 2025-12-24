------------------------------------------------------
--------------------- FRACTIONS ----------------------
------------------------------------------------------

data Fraction = Fraction Integer Integer deriving Show

denominatorOf (Fraction _ d) = d
numeratorOf (Fraction n _) = n

correctSignsOfFraction (Fraction n d) = Fraction newNum newDen
    where newDen = abs d
          newNum = if d < 0 then -n else n

reduceFraction (Fraction n d) = correctSignsOfFraction $ Fraction (n `div` divisor) (d `div` divisor)
    where divisor = gcd (abs n) (abs d)

instance Num Fraction where
  (Fraction n1 d1) + (Fraction n2 d2) =
    reduceFraction $ Fraction (n1*d2 + n2*d1) (d1*d2)

  (Fraction n1 d1) - (Fraction n2 d2) =
    reduceFraction $ Fraction (n1*d2 - n2*d1) (d1*d2)

  (Fraction n1 d1) * (Fraction n2 d2) =
    reduceFraction $ Fraction (n1*n2) (d1*d2)

  negate (Fraction n d) = 
    Fraction (-n) d

  abs (Fraction n d) =
    Fraction (abs n) (abs d)

  signum (Fraction n d) =
    Fraction (signum (n*d)) 1

  fromInteger n =
    Fraction n 1

inverse (Fraction n d) = Fraction d n

isZero (Fraction n d) = n == 0

asFraction number = fromInteger $ toInteger number







-----------------------------------------------------
--------------------- MATRICES ----------------------
-----------------------------------------------------

subtractRowNTimes :: [Fraction] -> [Fraction] -> Fraction -> [Fraction]
subtractRowNTimes row1 row2 n = map (\(x, y) -> x - y * n) (zip row1 row2)

reduceIndex :: [[Fraction]] -> Int -> Int -> [[Fraction]]
reduceIndex matrix i j = result
    where rowOfItem = matrix !! i
          item = rowOfItem !! j
          newRowOfItem = map (\x -> x * inverse item) rowOfItem
          jthColumnOfEachRow = map (!! j) matrix
          newMatrix = [subtractRowNTimes row newRowOfItem multiplier | (multiplier, row) <- zip jthColumnOfEachRow matrix]
          result = (take i newMatrix) ++ [newRowOfItem] ++ (drop (i+1) newMatrix)

findNonZero :: [Fraction] -> Int -> Int
findNonZero [] _ = -1
findNonZero (x:xs) i = if isZero x then findNonZero xs (i+1) else i

swapPositions :: [a] -> Int -> Int -> [a]
swapPositions list i j = listBeforeA ++ [list !! b] ++ listBetween ++ [list !! a] ++ listAfterB
    where a = min i j
          b = max i j
          listBeforeA = take a list
          listAfterB = drop (b+1) list
          listBetween = take (b - a - 1) (drop (a+1) list)

rrefImpl :: [[Fraction]] -> Int -> Int -> Int -> [[Fraction]]
rrefImpl matrix numColumns i j
    | i >= length matrix = matrix
    | j >= numColumns = matrix
    | isMijZero && canSwap = rrefImpl swappedMatrix numColumns i j
    | isMijZero && not canSwap = rrefImpl matrix numColumns i (j+1) -- find first row where j is non 0
    | otherwise = rrefImpl (reduceIndex matrix i j) numColumns (i+1) (j+1)
    where isMijZero = isZero ((matrix !! i) !! j)
          jthColumn = map (!! j) matrix
          nextNonZeroIndex = findNonZero (drop i jthColumn) i
          canSwap = nextNonZeroIndex /= -1
          swappedMatrix = swapPositions matrix i nextNonZeroIndex


rrefFractionMatrix :: [[Fraction]] -> Int -> [[Fraction]]
rrefFractionMatrix matrix numColumns = rrefImpl matrix numColumns 0 0

toFractionMatrix :: [[Int]] -> [[Fraction]]
toFractionMatrix matrix = map (map asFraction) matrix

toIntegerMatrix :: [[Fraction]] -> [[Integer]]
toIntegerMatrix matrix = integerMatrix
    where denominators = map (map denominatorOf) matrix
          lcmOfDenominators = map (foldr1 lcm) denominators
          newFractionalMatrix = [ map (\x -> x * fromInteger mult) row | (mult, row) <- zip lcmOfDenominators matrix]
          integerMatrix = map (map numeratorOf) newFractionalMatrix

rref matrix numColumns = toIntegerMatrix $ rrefFractionMatrix (toFractionMatrix matrix) numColumns






----------------------------------------------------
-------------- PROBLEM SPECIFIC CODE ---------------
----------------------------------------------------

data Machine = Machine Int [[Int]] [Int] deriving Show

veryBigValue = 10000000000000000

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

readButtons :: String -> [Int]
readButtons buttonsStr = buttonIndices
    where filteredButtonsStr = tail $ init buttonsStr
          buttonIndices = map read $ splitByComma filteredButtonsStr

buttonsToOneHotImpl :: Int -> Int -> [[Int]] -> [[Int]]
buttonsToOneHotImpl targetN currentN buttonsList
    | currentN == targetN = []
    | otherwise = [if currentN `elem` buttons then 1 else 0 | buttons <- buttonsList] : (buttonsToOneHotImpl targetN (currentN+1) buttonsList)

buttonsToOneHot :: Int -> [[Int]] -> [[Int]]
buttonsToOneHot n buttons = buttonsToOneHotImpl n 0 buttons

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
          joltages = readJoltages joltageStr
          buttons = map readButtons buttonsList

minOfList :: [Int] -> Int
minOfList [x] = x
minOfList (x:xs) = min x (minOfList xs)

maxPressesForButton :: [Int] -> [Int] -> Int
maxPressesForButton joltages buttonKeys = minOfList[joltages!!key | key <- buttonKeys]

transpose :: [[a]] -> [[a]]
transpose ([]:_) = []
transpose x = (map head x) : transpose (map tail x)

findFreeColumnIndices :: [[Integer]] -> [Int]
findFreeColumnIndices matrix = [i | (i, column) <- zip [0..] columnsOfMatrix, not $ hasOnlyOneNonZeroValue column]
    where columnsOfMatrix = transpose (map init matrix)
          hasOnlyOneNonZeroValue column = length (filter (\x -> x /= 0) column) == 1

allCombinations :: [(Int, Int)] -> [[(Int, Int)]]
allCombinations [] = [[]]
allCombinations ((button, maxPresses):xs) = concat [ map (\x -> thisOption:x) combinationsOfXs | thisOption <- optionsOfThisButton]
    where combinationsOfXs = allCombinations xs
          optionsOfThisButton = [ (button, numPresses) | numPresses <- [0..maxPresses]]


findNonZeroIndex :: [Integer] -> Int -> Int
findNonZeroIndex [] _ = -1
findNonZeroIndex (x:xs) i = if x == 0 then findNonZeroIndex xs (i+1) else i

findRowForPivotColumn :: [[Integer]] -> Int -> [Integer]
findRowForPivotColumn matrix column = if nonZeroIndex == -1 then error "Not a valid matrix" else matrix !! nonZeroIndex
    where columnValues = map (\x -> x !! column) matrix
          nonZeroIndex = findNonZeroIndex columnValues 0

solveForColumnWithRref :: [Integer] -> [(Int, Int)] -> Int -> Integer
solveForColumnWithRref rrefRow freeValues column = if isResultValid then result else veryBigValue
    where divisor = rrefRow !! column
          valuesToSum = (last rrefRow) : [ - (rrefRow !! freeCol) * (toInteger freeColValue) | (freeCol, freeColValue) <- freeValues]
          mySum = sum valuesToSum
          result = mySum `div` divisor
          isResultValid = (mySum `mod` divisor == 0) && (result >= 0)

solveWithRrefAndFreeValues :: [[Integer]] -> [(Int, Int)] -> [Integer]
solveWithRrefAndFreeValues matrix freeValues = [ if col `elem` freeColumns then freeValueOfColumn col else solveForColumnWithRref (findRowForPivotColumn matrix col) freeValues col | col <- [0..(numColumns - 1)]]
    where numColumns = length (head matrix) - 1
          freeColumns = map fst freeValues
          freeValueOfColumn column = toInteger $ snd ((filter (\x -> fst x == column) freeValues) !! 0)

factoryImpl :: Machine -> Integer
factoryImpl (Machine _ buttons joltages) = minOfSolutions
    where oneHotButtons = buttonsToOneHot (length joltages) buttons
          augmentedMatrix = zipWith (++) oneHotButtons (map (\x -> [x]) joltages)
          reducedMatrix = rref augmentedMatrix (length buttons)
          buttonMaxPresses = map (maxPressesForButton joltages) buttons
          freeColumnIndices = findFreeColumnIndices reducedMatrix
          freeColumnIndicesWithMaxPresses = [ (i, buttonMaxPresses !! i) | i <- freeColumnIndices]
          allFreeColumnCombinations = allCombinations freeColumnIndicesWithMaxPresses
          allSolutions = map (solveWithRrefAndFreeValues reducedMatrix) allFreeColumnCombinations
          sumOfSolutions = map sum allSolutions
          minOfSolutions = minimum sumOfSolutions

factory :: [Machine] -> Integer
factory machines = sum $ map factoryImpl machines

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ factory $ parseInput $ lines input