module Main (main) where

import MazeGenerator
import System.Environment (getArgs)
import Control.Monad.Random (evalRandIO)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [wStr, hStr, sxStr, syStr, gxStr, gyStr, growthStr] -> do
            let w          = read wStr
                h          = read hStr
                startPos   = (read sxStr, read syStr)
                endPos     = (read gxStr, read gyStr)
                growth     = read growthStr :: Float
            maze <- evalRandIO $ generateMaze w h startPos endPos growth
            putStrLn $ printMaze maze
        _ -> putStrLn "Usage: MazeGenerator <width> <height> <startX> <startY> <endX> <endY> <growthFactor>"