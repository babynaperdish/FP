module Maze ( 
    MazeState(..),
    MazeLog(..),
    Maze,
    findPath,
    exampleMaze,
    RWS.runRWS  -- экспортируем runRWS
) where

import qualified Control.Monad.RWS as RWS

data Room = Room {
    name :: String,
    connections :: [String]
} deriving (Show, Eq)

type Maze = [(String, Room)]

data MazeLog = MazeLog {getLog :: [String]}

instance Semigroup MazeLog where
    (MazeLog log1) <> (MazeLog log2) = MazeLog (log1 ++ log2)

instance Monoid MazeLog where
    mempty = MazeLog []
    mappend = (<>)

data MazeState = MazeState {
    currentRoom :: String,
    visitedRooms :: [String],
    path :: [String]
} deriving (Show)

type MazeRWS res = RWS.RWS Maze MazeLog MazeState res

findRoom :: String -> MazeRWS Room
findRoom name = 
    RWS.ask >>= \maze ->
    case lookup name maze of
        Just room -> return room
        Nothing -> error $ "Room is not found: " ++ name

findConnections :: String -> MazeRWS (String, [String])
findConnections name = 
    findRoom name >>= \room ->
    return (name, connections room)
    
makeVisited :: String -> MazeRWS ()
makeVisited room =
    RWS.get >>= \s ->
    RWS.put (s { currentRoom = room,
             visitedRooms = room : visitedRooms s,
             path = path s ++ [room] })

getCurrentRoom :: MazeRWS String
getCurrentRoom = fmap currentRoom RWS.get

getVisitedRooms :: MazeRWS [String]
getVisitedRooms = fmap visitedRooms RWS.get

findPath :: String -> String -> MazeRWS Bool
findPath start finish =
    makeVisited start >>
    (getCurrentRoom >>= \current ->
        if current == finish 
            then RWS.tell (MazeLog ["FINISH reached: " ++ finish]) >> return True
            else findConnections current >>= \(_, paths) -> 
                go current paths finish)

go :: String -> [String] -> String -> MazeRWS Bool
go _ [] _ = return False
go current (next:rest) finish =
    RWS.get >>= \s ->
    let visited = visitedRooms s
    in if next `elem` visited
        then go current rest finish
        else
            makeVisited next >>
            (getCurrentRoom >>= \cur ->
                if cur == finish
                    then RWS.tell (MazeLog ["FINISH reached: " ++ finish]) >> return True
                    else findConnections cur >>= \(_, paths) ->
                        go cur paths finish >>= \found ->
                        if found
                            then return True
                            else 
                                RWS.modify (\s -> s {path = init (path s)}) >>
                                RWS.tell (MazeLog ["Backtrack from " ++ next]) >>
                                go current rest finish)

exampleMaze :: Maze
exampleMaze = 
    [ ("start", Room "start" ["room2", "room1"])
    , ("room1", Room "room1" ["start", "room3", "room4"])
    , ("room2", Room "room2" ["start", "room4"])
    , ("room3", Room "room3" ["room1", "room5"])
    , ("room4", Room "room4" ["room2"]) 
    , ("room5", Room "room5" ["room3", "room6", "finish"])
    , ("room6", Room "room6" ["room5"])
    , ("finish", Room "finish" ["room5"])
    ]
