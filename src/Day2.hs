module Day2 (answers) where

import Debug.Trace
import Data.Maybe
import Data.List

testInputFile :: String
testInputFile = "res/Day2_test_input.txt"

inputFile :: String
inputFile = "res/Day2_input.txt"

readInput :: String -> IO String
readInput = readFile

-- | The (ordered) waypoints
waypoints :: [Char]
waypoints = ['r', 'o', 'y', 'g', 'b', 'v']

-- | The distance from one waypoint to the other  
distance :: Char -> Char -> Int
distance i j | ik == jk  = length waypoints
             | otherwise = (jk - ik) `mod` length waypoints
             where
               ik = fromJust $ elemIndex i waypoints
               jk = fromJust $ elemIndex j waypoints

-- | Counts the number of letters in the program
counts :: String -> [(Char, Int)]
counts xs = map (\ys -> (head ys, length ys)) (group (sort xs))

-- | Returns the long distance from the current waypoint
longestDistance :: Char -> [(Char, Int)] -> Char
longestDistance x0 xs = snd z where
    z   = last ys'
    ys' = sort ys
    ys  = map (\(c, _) -> (distance x0 c, c)) xs

-- | Consumes a count
consumeCount :: Char -> [(Char, Int)] -> [(Char, Int)]
consumeCount x ((y, n):ys) | x == y && n == 1 = ys
                           | x == y && n >  1 = (y, n - 1) : ys
                           | otherwise        = (y, n) : consumeCount x ys
consumeCount _ [] = []

-- | Part 1
answer1 :: String -> Int
answer1 ys = answer1' ('r':ys) where
    answer1' (x0:x1:xs) = distance x0 x1 + answer1' (x1:xs)
    answer1' _          = 0
 
-- | Part 2
answer2 :: String -> Int
answer2 ys = answer2' 'r' (counts ys) where
    answer2' _ [] = 0
    answer2' x zs = distance x z + answer2' z zs' where
        z   = longestDistance x zs
        zs' = consumeCount z zs 

answers :: IO [Int]
answers = do
    input <- readInput inputFile
    return [answer1 input, answer2 input]
