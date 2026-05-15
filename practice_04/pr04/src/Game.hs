{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}

module Game
    ( runGame
    , playGame
    , loadMazeFromFile
    ) where

import MyStateT
import Types
import Control.Monad.Trans (lift)
import Control.Monad.Reader (ReaderT(..), ask)
import Control.Monad.Writer (WriterT(..), tell)
import System.IO (readFile, putStrLn, getLine)

initialState = GameState {
    currentRoom = "start",
    path = []
}

loadMazeFromFile :: FilePath -> IO Maze
loadMazeFromFile path = do
    content <- readFile path
    return (read content)

runGame :: GameMonad a -> Maze -> GameState -> IO (a, GameState, GameLog)
runGame game maze initialState = do
    ((result, finalState), log) <- runReaderT (runWriterT (runMyStateT game initialState)) maze
    return (result, finalState, log)
--reader

getMaze :: GameMonad Maze
getMaze = lift $ lift $ ask

findRoom :: String -> GameMonad Room
findRoom name = do
    maze <- getMaze
    case filter (\r -> roomName r == name) maze of
        [room] -> return room
        _      -> error $ "Комната не найдена: " ++ name

--writer

gameLog :: String -> GameMonad ()
gameLog msg = lift $ tell (GameLog [msg])

-- иошки

putStrLnIO :: String -> GameMonad ()
putStrLnIO msg = lift $ lift $ lift $ putStrLn msg

getLineIO :: GameMonad String
getLineIO = lift $ lift $ lift $ getLine

--стейтики

showConnections :: GameMonad ()
showConnections = do
    state <- get
    room <- findRoom (currentRoom state)
    putStrLnIO $ "Доступные комнаты: " ++ show (connections room)

canMoveTo :: String -> GameMonad Bool
canMoveTo roomName' = do
    state <- get
    room <- findRoom (currentRoom state)
    return $ roomName' `elem` connections room

moveTo :: String -> GameMonad ()
moveTo roomName' = do
    state <- get
    room <- findRoom roomName'
    let newState = state
            { currentRoom = roomName room
            , path = path state ++ [roomName room]
            }
    put newState
    gameLog $ "Переместились в комнату: " ++ roomName room
    putStrLnIO $ "Вы вошли в комнату: " ++ roomName room

playGame :: GameMonad ()
playGame = do
    state <- get
    let current = currentRoom state
    
    if current == "finish"
        then do
            putStrLnIO "===================================="
            putStrLnIO "Поздравляем! Вы нашли выход из лабиринта!"
            putStrLnIO "===================================="
            gameLog "Игра завершена: игрок достиг финиша"
        else do
            putStrLnIO ""
            putStrLnIO $ "Вы находитесь в комнате: " ++ current
            putStrLnIO $ "Пройденный путь: " ++ show (path state)
            putStrLnIO "------------------------------------"
            putStrLnIO "Введите команду:"
            putStrLnIO "  <название комнаты> - перейти в комнату"
            putStrLnIO "  соседи             - показать соседние комнаты"
            putStrLnIO "  путь               - показать пройденный путь"
            putStrLnIO "  выход              - завершить игру"
            putStrLnIO "------------------------------------"
            command <- getLineIO
            
            case command of
                "выход" -> do
                    putStrLnIO "Игра завершена по желанию игрока."
                    gameLog "Игра завершена: игрок вышел"
                
                "соседи" -> do
                    showConnections
                    playGame
                
                "путь" -> do
                    putStrLnIO $ "Пройденный путь: " ++ show (path state)
                    playGame
                
                roomName' -> do
                    canMove <- canMoveTo roomName'
                    if canMove
                        then do
                            moveTo roomName'
                            playGame
                        else do
                            putStrLnIO $ "Невозможно попасть в комнату '" ++ roomName' ++ "'!"
                            putStrLnIO "Выберите одну из доступных комнат."
                            playGame