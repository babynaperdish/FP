module Main where

import MyStateT
import Types
import Game
import System.IO (putStrLn, getLine)

main :: IO ()
main = do
    putStrLn "========================================"
    putStrLn "===      Игра 'Лабиринт'        ==="
    putStrLn "========================================"
    putStrLn ""
    putStrLn "Загрузка из файла maze.txt...."
    putStrLn "----------------------------------------"
    choice <- getLine
    
    maze <- loadMazeFromFile "maze.txt"
    
    putStrLn ""
    putStrLn "========================================"
    putStrLn "Игра началась! Вы в комнате 'start'."
    putStrLn "Ваша цель - добраться до комнаты 'finish'."
    putStrLn "========================================"
    
    (_, finalState, gameLog) <- runGame playGame maze initialGameState 
    
    putStrLn ""
    putStrLn "========================================"
    putStrLn "===        Игра завершена            ==="
    putStrLn "========================================"
    putStrLn ""
    putStrLn "=== Итоговый лог перемещений ==="
    mapM_ putStrLn (reverse $ getLog gameLog)
    putStrLn ""
    putStrLn $ "Пройденный путь: " ++ show (path finalState)
    putStrLn $ "Количество шагов: " ++ show (length (path finalState) - 1)
    putStrLn ""
    putStrLn "Спасибо за игру!"
