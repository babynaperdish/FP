module Types where

import Control.Monad.Reader
import Control.Monad.Writer
import MyStateT

data Room = Room {
    roomName :: String,
    connections :: [String]
} deriving (Show, Eq, Read)

type Maze = [Room]

data GameState = GameState {
    currentRoom :: String,
    path :: [String]
} deriving (Show)

type GameMonad a = MyStateT GameState (WriterT GameLog (ReaderT Maze IO)) a

data GameLog = GameLog {getLog :: [String]}

instance Semigroup GameLog where
    GameLog log1 <> GameLog log2 = GameLog (log1 ++ log2)

instance Monoid GameLog where
    mempty = GameLog []
    mappend = (<>)

initialGameState :: GameState
initialGameState = GameState
    { currentRoom = "start"
    , path = ["start"]
    }

-- MonadFail, Monoid, MonadTrans

