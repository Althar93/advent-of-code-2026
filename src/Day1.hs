module Day1 (answers) where

import Data.List
import Data.Ord

testInputFile :: String
testInputFile = "res/Day1_test_input.txt"

inputFile :: String
inputFile = "res/Day1_input.txt"

readInput :: String -> IO [Int]
readInput file = do
    content <- readFile file
    return $ map read (lines content)

-- | Part 1
answer1 :: [Int] -> Int
answer1 xs = product (take 3 xs'') where
    xs''   = map head $ sortBy (comparing (Down . length)) xs'
    xs'    = (group . sort) xs

-- | Part 2
answer2 :: [Int] -> Int
answer2 xs = product (take 3 xs'') where 
    xs''   = map head $ sortBy (comparing length) xs'
    xs'    = (group . sort) xs

answers :: IO [Int]
answers = do
    input <- readInput inputFile
    return [answer1 input, answer2 input]
