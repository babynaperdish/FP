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

type MazeRWS res = PWS Maze MazeLog MazeState res

findRoom :: String -> MazeRWS Room
findRoom name = 
    ask >>= \maze ->
    case lookup name maze of
        Just room -> return room
        Nothing -> error $ "Room is not found: " ++ name

findConnections :: String -> MazeRWS [(String, String)]
findConnections name = 
    findRoom name >>= \room ->
    return (room connections)
    
makeVisited :: String -> MazeRWS()
makeVisited room =
    get >>= \s ->
    put (s {currentRoom = room,
    visitedRooms = room : visitedRooms s,
    path = path s ++ [room]})

findPath :: String -> String -> MazeRWS Bool
findPath start finish =
    findConnections start >>= \paths -> 
    


exampleMaze :: Maze
exampleMaze = Map.fromList
    [ ("start", ["room1", "room2"])
    , ("room1", ["start", "room3", "room4"])
    , ("room2", ["start", "room4"])
    , ("room3", ["room1", "room5"])
    , ("room4", ["room1", "room2"]) 
    , ("room5", ["room3", "finish", "room6"])
    , ("room6", ["room5"])
    , ("finish", ["room5"])
    ]

rwsExample :: RWS.RWS Int [String] Int Int
rwsExample =
    RWS.ask >>= \maze ->                                 -- коэффициент из Reader
    RWS.get >>= \(current, path) -> 
        if current == "finish"
            then return (Just path)  
            else 
                                                  -- текущее состояние (счетчик)
    RWS.put (dfs finish) >>                                    -- изменение состояния
    RWS.tell ["Go to " ++ show (path)] >>   -- логирование действия
    return (path ++ )  

findPath :: RWS.RWS Maze [String] Maze (Maybe [Room])
findPath maze start finish = 
    let initialState = (start, [start])
        (resultRWS, logsRWS, finalStateRWS) = RWS.runRWS (dfs finish) initialState
