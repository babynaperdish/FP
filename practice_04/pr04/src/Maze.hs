{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleContexts #-}

module Maze
    ( 
    ) where

import qualified Control.Monad.Reader as R

data Room = Room {
    name :: String,
    connections :: [String]
} deriving (Show, Eq)

type Maze = [(String, Room)]

data GameState = GameState {
    currentRoom :: String,
    path :: [String]
} deriving (Show)

data GameLog = MazeLog {getLog :: [String]}

instance Semigroup GameLog where
    GameLog log1 <> GameLog log2 = GameLog (log1 ++ log2)

instance Monoid GameLog where
    mempty = GameLog []
    mappend = (<>)

findConnections :: String -> MazeRWS (String, [String])
findConnections name = 
    findRoom name >>= \room ->
    return (name, connections room)

--перенеси в main
initialState = GameState {
    currentRoom = "start",
    path = []
}

runGame :: Maze -> GameState 
        -> MyStateT GameState --t1(
                    (WriterT GameLog (ReaderT Maze IO)) a --
        -> IO (((a, GameState), GameLog), Maze)
runGame maze initialState game = do
    let myStateLayer  = runMyStateT game initialState
    let writerLayer   = runWriterT myStateLayer
    let readerLayer   = runReaderT writerLayer maze
    result <- readerLayer
    return result

moveTo :: String -> MyStateT GameState
                    (WriterT GameLog (ReaderT Maze IO)) a
        -> IO (((a, GameState), GameLog), Maze) ()
    state <- myGet
    room <- findRoom roomName'
    let newState = state { 
        currentRoom = roomName room,
        path = path state ++ [roomName room]
    }
    myPut newState
    gameLog $ "Переместились в комнату: " ++ roomName room
    putStrLnIO $ "Вы вошли в комнату: " ++ roomName room


-- MonadFail, Monoid, MonadTrans

