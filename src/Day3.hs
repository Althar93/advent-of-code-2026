module Day3 (answers) where

import Debug.Trace
import Data.Maybe
import Data.List

testInputFile :: String
testInputFile = "res/Day3_test_input.txt"

inputFile :: String
inputFile = "res/Day3_input.txt"

-- | A corner coordinate
type Coord = (Int, Int)

-- | Extracts all trees from the input map as coordinates
extractTrees :: String -> [Coord]
extractTrees xs = [(x,y) | let xss = lines xs, x <- [0..length (head xss) - 1], y <- [0..length xss - 1], ((xss !! y) !! x) == '#']

readInput :: String -> IO [Coord]
readInput file = do
    content <- readFile file
    return $ extractTrees content

unique :: Eq a => [a] -> Bool
unique [] = True
unique (x:xs) = notElem x xs && unique xs

-- | Determine if a set of 4 points form a square (not rotated)
-- | Points are assumed to be unique
treeSquare :: Coord -> Coord -> Coord -> Coord -> Bool
treeSquare (x0, y0) (x1, y1) (x2, y2) (x3, y3) = case (xs, ys) of
        ([minX, maxX], [minY, maxY]) -> maxX - minX == maxY - minY
        _                            -> False
        where
            xs = sort $ nub [x0, x1, x2, x3]
            ys = sort $ nub [y0, y1, y2, y3]

-- | Determine if a set of 4 points form a square (could be rotated) 
-- | Points are assumed to be unique
treeSquareR :: Coord -> Coord -> Coord -> Coord -> Bool
treeSquareR (x0, y0) (x1, y1) (x2, y2) (x3, y3) = side > 0 && (all (==side) sides) && (all (==2*side) diagonals) where
    side      = head sides
    diagonals = drop 4 ds
    sides     = take 4 ds
    ds        = sort [d01, d02, d03, d12, d13, d23]
    d01       = (x1 - x0) ^ 2 + (y1 - y0) ^ 2
    d02       = (x2 - x0) ^ 2 + (y2 - y0) ^ 2
    d03       = (x3 - x0) ^ 2 + (y3 - y0) ^ 2
    d12       = (x2 - x1) ^ 2 + (y2 - y1) ^ 2
    d13       = (x3 - x1) ^ 2 + (y3 - y1) ^ 2
    d23       = (x3 - x2) ^ 2 + (y3 - y2) ^ 2

findHSide :: [Coord] -> Coord -> [Coord]
findHSide xs (x0,y0) = filter (\(x,y) -> y == y0 && x /= x0) xs

findVSide :: [Coord] -> Coord -> [Coord]
findVSide xs (x0,y0) = filter (\(x,y) -> x == x0 && y /= y0) xs

findNESide :: [Coord] -> Coord -> [Coord]
findNESide xs (x0, y0) = filter (\(x,y) -> x /= x0 && y /= y0 && abs(x - x0) `div` abs(y - y0) == 1) xs

findSESide :: [Coord] -> Coord -> [Coord]
findSESide xs (x0, y0) = filter (\(x,y) -> x /= x0 && y /= y0 && abs(x - x0) `div` abs(y - y0) == 1) xs

-- Removes an element
removed :: [Coord] -> Coord -> [Coord]
removed [] _     = []
removed (x:xs) y = if x == y then xs else x : removed xs y

squares :: [Coord] -> [[Coord]]
squares xs = nub [sort [a,b,c,d] | a <- xs, let hside = findHSide xs a, let vside = findVSide xs a, b <- hside, c <- vside, d <- findHSide xs c, treeSquare a b c d]

squaresR :: [Coord] -> [[Coord]]
squaresR xs = nub [sort [a,b,c,d] | a <- xs, let axs = removed xs a, b <- axs, let bxs = removed axs b, c <- bxs, let cxs = removed xs c, d <- cxs, treeSquareR a b c d]

-- | Part 1
answer1 :: [Coord] -> Int
answer1 xs = length $ squares xs   

-- | Part 2
answer2 :: [Coord] -> Int
answer2 xs = length $ squaresR xs 

answers :: IO [Int]
answers = do
    input <- readInput inputFile
    mapM_ print (squaresR input)
    return [answer1 input, answer2 input]
