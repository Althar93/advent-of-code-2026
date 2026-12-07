module Common (evaluateAndPrint) where

import Data.Time

-- | Evaluates and prints the result of the computation
evaluateAndPrint :: (Show a) => String -> IO a -> IO ()
evaluateAndPrint s m = do
    startTime <- getCurrentTime
    answer <- m
    putStr $ s ++ " : " ++ show answer
    endTime <- getCurrentTime
    let time = diffUTCTime endTime startTime
    putStr $ " ; took " ++ show time ++ " to execute\n"
