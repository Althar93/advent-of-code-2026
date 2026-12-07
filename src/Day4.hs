module Day4 (answers) where

import Debug.Trace
import Data.List
import Data.Ord
import Data.Function
import Data.Foldable
import Data.Maybe
import Data.List.Split
import Control.Monad

testInputFile :: String
testInputFile = "res/Day4_test_input.txt"

inputFile :: String
inputFile = "res/Day4_input.txt"

readInput :: String -> IO [String]
readInput file = do
    content <- readFile file
    return $ lines content

-- | The instructions
instructions :: String
instructions = "roygbv"

-- | Matches & mutates an instruction
matchInstruction :: Char -> Char -> Maybe Char
matchInstruction x '?' = Just x 
matchInstruction '?' y = Just y
matchInstruction x   y = if x == y then Just x else Nothing

-- | Matches the chunks & mutates it 
matchChunk :: String -> String -> Maybe String
matchChunk xs ys = if all isJust zs then Just $ catMaybes zs else Nothing where 
     zs = zipWith matchInstruction xs (ys ++ repeat '?')

-- | Matches the bar code
matchBarCode :: String -> String -> Maybe String
matchBarCode xs ys = foldM matchChunk xs chunks where
    chunkSize = length xs             :: Int
    chunks    = chunksOf chunkSize ys :: [String]

-- | Matches the instructions
minInstructions :: String -> Int
minInstructions ys = case catMaybes [matchBarCode xs ys | n <- [1..length ys], let xs = replicate n '?'] of
    [] -> error "Failed to find min instructions"
    zs -> (length . head) zs

-- | Part 1
answer1 :: [String] -> Int
answer1 xs = sum $ map minInstructions xs   

-- | Part 2
answer2 :: [String] -> Int
answer2 xs = minInstructions $ concat xs

answers :: IO [Int]
answers = do
    input <- readInput inputFile
    return [answer1 input, answer2 input]
