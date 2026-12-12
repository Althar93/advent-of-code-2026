module Day5 (answers) where

import Parser
import Data.List
import Debug.Trace

-- | An instruction
data Instruction = Number Int | Mul Int | Div Int | Replace Int Int | Oct | Backspace deriving (Show, Eq, Ord)

testInputFile :: String
testInputFile = "res/Day5_test_input.txt"

inputFile :: String
inputFile = "res/Day5_input.txt"

-- | Parse input
parseInput :: Parser [Instruction]
parseInput = some parseInstruction where
    parseInstruction = parseSpaces >> parseNumber <|> parseMul <|> parseDiv <|> parseReplace <|> parseOct <|> parseBackspace
    parseNumber = do
        _ <- parseChar '['
        n <- parseInt
        _ <- parseChar ']'
        return $ Number n
    parseMul = do
        _ <- parseChar '['
        _ <- parseChar '*'
        n <- parseInt 
        _ <- parseChar ']'
        return $ Mul n
    parseDiv = do
        _ <- parseChar '['
        _ <- parseChar '/'
        n <- parseInt
        _ <- parseChar ']'
        return $ Div n
    parseReplace = do
        _ <- parseChar '['
        n <- parseInt
        _ <- parseString "->"
        m <- parseInt
        _ <- parseChar ']'
        return $ Replace n m 
    parseOct = do
        _ <- parseString "[oct]"
        return Oct
    parseBackspace = do
        _ <- parseString "[bksp]"
        return Backspace

-- | Reads the input
readInput :: String -> IO [Instruction]
readInput file = do
    content <- readFile file
    return $ runParser parseInput content

-- | Returns the number of digits in the number 
digitCount :: Int -> Int 
digitCount 0 = 0
digitCount n = 1 + digitCount (n `div` 10)

-- | Converts a decimal number to its octal form
octal :: Int -> Int
octal 0 = 0
octal n = read $ concatMap show (reverse (octal' n)) where 
    octal' 0 = []
    octal' x = (x `mod` 8) : octal' (x `div` 8)

-- | Run instruction 
runInstruction :: Int -> Instruction -> Int
runInstruction x (Number y)     = if x == 0 then y else x * 10 + y
runInstruction x (Mul y)        = x * y
runInstruction x (Div y)        = x `div` y 
runInstruction x (Replace x' y) = read $ map (\z -> if z == head (show x') then head (show y) else z) (show x)
runInstruction x Oct            = octal x
runInstruction x Backspace      = if digitCount x <= 1 then 0 else read $ init (show x)

-- | Runs the specified instructions
runInstructions :: [Instruction] -> Int
runInstructions = foldl runInstruction 0

-- | Generates all possible permutations given up to n number of instructions
generateInstructionPermutations :: [Instruction] -> Int -> [[Instruction]]
generateInstructionPermutations xs m = nub . sort $ concat [permutations' n | n <- [1..m]] where
    permutations' 0 = [[]]
    permutations' n = [y:ys | y <- xs, ys <- permutations' (n - 1)]

-- | Generates an infinite number of permutations with digit count less than 4
--generateInfinitePermutations :: [Instruction] -> [(Int, [Instruction])]
--generateInfinitePermutations xs = nubBy (\(x, _) (x', _) -> x == x') . sort $ yss where
    --takeWhile (\(z, _) -> digitCount z <= 4) [(z, y:ys) | y <- xs, ys <- repeat xs, let z = runInstructions (y:ys)]

-- | Recurses through permutations which don't produce results with more than 4 digits
recursivePermutationsDFS :: [Instruction] -> [Instruction] -> [Int] -> [(Int, [Instruction])]
recursivePermutationsDFS xs ys ns = trace (show n) $ (n, ys) : concat [recursivePermutationsDFS xs (ys++[y]) ns' | y <- xs'] where
                                -- Only interested in instructions which will yield a different result & 4 digits or less
                                xs' = [x | x <- xs, let n' = runInstruction n x, digitCount n' <= 4 && n' `notElem` ns' ] 
                                ns' = nub (n:ns)
                                n   = runInstructions ys

recursivePermutationsBFS :: [Instruction] -> [Instruction] -> [Int] -> [(Int, [Instruction])]
recursivePermutationsBFS xs ys ns = trace (show ns') $ nsys'' ++ concat [recursivePermutationsBFS xs ys' ns' | ys' <- ys''] where
    -- Separate the results & instructions
    (ns', ys'') = unzip nsys'' :: ([Int], [[Instruction]])
    -- Exclude instructions which yield the same result
    nsys''      = nubBy (\(n, _) (m, _) -> n == m) nsys' :: [(Int, [Instruction])]
    -- Run all possible instructions & log the result
    nsys'       = [(n', ys++[y]) | y <- xs, n <- ns, let n' = runInstruction n y, digitCount n' <= 4 && n' `notElem` ns] :: [(Int, [Instruction])]

generateInfinitePermutations :: [Instruction] -> [(Int, [Instruction])]
generateInfinitePermutations xs = sort $ recursivePermutationsDFS xs [] []

-- | Part 1
answer1 :: [Instruction] -> Int
answer1 xs = trace (unlines (map show yss')) $ sum $ map fst yss' where
    yss' = (nubBy (\(x, _) (x', _) -> x == x') . sort) yss 
    yss  = map (\ys -> (runInstructions ys, ys)) xss
    xss  = generateInstructionPermutations xs 3
   
-- | Part 2
answer2 :: [Instruction] -> Int
answer2 xs = sum $ map fst yss' where
    yss' = generateInfinitePermutations xs--trace (unlines (map show yss')) $ sum $ map fst yss' where
    --yss' = (nubBy (\(x, _) (x', _) -> x == x') . sort) yss 
    --yss  = map (\ys -> (runInstructions ys, ys)) xss
    --xss  = generateInstructionPermutations xs 20

answers :: IO [Int]
answers = do
    input <- readInput testInputFile
    --print $ octal 173
    --print $ generateInstructionPermutations input 3
    --print $ digitCount 16
    --print $ runInstructions [(Number 4), (Mul 20), Backspace ]
    return [answer1 input, answer2 input]
