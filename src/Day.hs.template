module Day1 (answers) where

import Parser

testInputFile :: String
testInputFile = "res/Day1_test_input.txt"

inputFile :: String
inputFile = "res/Day1_input.txt"

-- | Dummy parse input
parseInput :: Parser [Int]
parseInput = return []

readInput :: String -> IO [Int]
readInput file = do
    content <- readFile file
    return $ runParser parseInput content

-- | Part 1
answer1 :: [Int] -> Int
answer1 _ = 0
   
-- | Part 2
answer2 :: [Int] -> Int
answer2 _ = 0 

answers :: IO [Int]
answers = do
    input <- readInput inputFile
    return [answer1 input, answer2 input]
