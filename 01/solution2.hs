getNewDialPosition :: String -> Int -> Int
getNewDialPosition ('L':numDialsStr) currentDialPosition = (currentDialPosition - read numDialsStr) `mod` 100
getNewDialPosition ('R':numDialsStr) currentDialPosition = (currentDialPosition + read numDialsStr) `mod` 100
getNewDialPosition _ _ = error "Bad input: does not start with L or R"

getNumVisitsToZero :: String -> Int -> Int
getNumVisitsToZero ('L':numDialsStr) currentDialPosition = ((100 - currentDialPosition + (read numDialsStr :: Int)) `div` 100) - (if currentDialPosition == 0 then 1 else 0)
getNumVisitsToZero ('R':numDialsStr) currentDialPosition = (currentDialPosition + (read numDialsStr :: Int)) `div` 100
getNumVisitsToZero _ _ = error "Bad input: does not start with L or R"

secretEntranceImpl :: Int -> Int -> [String] -> Int
secretEntranceImpl answerAcc _ [] = answerAcc
secretEntranceImpl answerAcc currentDialPosition (firstRotation:remainingRotations) = secretEntranceImpl newAcc newDialPosition remainingRotations
    where newDialPosition = getNewDialPosition firstRotation currentDialPosition
          newAcc = answerAcc + getNumVisitsToZero firstRotation currentDialPosition

secretEntrance :: [String] -> Int
secretEntrance = secretEntranceImpl 0 50

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ secretEntrance $ lines input