module Main (main) where

import Maze
import qualified Control.Monad.RWS as RWS

main :: IO ()
main = do
    let initialState = MazeState {
            currentRoom = "start",
            visitedRooms = [],
            path = []
        }
        (result, finalState, MazeLog log) = RWS.runRWS (findPath "start" "finish") exampleMaze initialState

    putStrLn "========================================"
    putStrLn "LABYRINTH PATH FINDER"
    putStrLn "========================================"
    putStrLn "Movement log:"
    mapM_ putStrLn log
    putStrLn ""
    putStrLn "Result:"
    putStrLn $ "  Path found: " ++ show result
    putStrLn $ "  Path taken: " ++ show (path finalState)
    putStrLn "========================================"        
