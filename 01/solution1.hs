getNewDialPosition :: String -> Int -> Int
getNewDialPosition ('L':numDialsStr) currentDialPosition = (currentDialPosition - read numDialsStr) `mod` 100
getNewDialPosition ('R':numDialsStr) currentDialPosition = (currentDialPosition + read numDialsStr) `mod` 100
getNewDialPosition _ _ = error "Bad input: does not start with L or R"

secretEntranceImpl :: Int -> Int -> [String] -> Int
secretEntranceImpl answerAcc 0 [] = answerAcc + 1
secretEntranceImpl answerAcc _ [] = answerAcc
secretEntranceImpl answerAcc currentDialPosition (firstRotation:remainingRotations) = secretEntranceImpl newAcc newDialPosition remainingRotations
    where newDialPosition = getNewDialPosition firstRotation currentDialPosition
          isDialZeroAfterThisRotation = newDialPosition == 0
          newAcc = answerAcc + (if isDialZeroAfterThisRotation then 1 else 0)

secretEntrance :: [String] -> Int
secretEntrance = secretEntranceImpl 0 50

main :: IO ()
main = do
    input <- getContents
    putStrLn $ show $ secretEntrance $ lines input