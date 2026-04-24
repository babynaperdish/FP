module Main where

import qualified Control.Monad.RWS as RWS
import qualified Data.Map as Map
import qualified Data.Set as Set

type Room = String
type Graph = Map.Map Room [Room]

type MazeEnv   = Graph
type MazeLog   = [String]
type MazeState = (Room, Set.Set Room, [Room])

type MazeRWS a = RWS.RWS MazeEnv MazeLog MazeState a

searchMaze :: Graph -> Room -> Room -> (Maybe [Room], [String])
searchMaze graph start finish =
    let (result, _, log) = RWS.runRWS (dfs finish) graph (start, Set.singleton start, [start])
    in (result, log)
  where
    dfs :: Room -> MazeRWS (Maybe [Room])
    dfs target =
        RWS.get >>= \(current, visited, path) ->
            if current == target
                then return (Just path)
                else
                    RWS.ask >>= \gr ->
                        let neighbors = Map.findWithDefault [] current gr
                            tryNeighbour neighbour =
                                if Set.member neighbour visited
                                    then return Nothing
                                    else
                                        RWS.get >>= \oldState ->
                                        RWS.tell ["Move from " ++ current ++ " to " ++ neighbour] >>
                                        let newVisited = Set.insert neighbour visited
                                            newPath     = path ++ [neighbour]
                                        in
                                        RWS.put (neighbour, newVisited, newPath) >>
                                        dfs target >>= \result ->
                                        case result of
                                            Just _ -> return result
                                            Nothing -> 
                                                RWS.tell ["Going back from " ++ neighbour ++ " to " ++ current] >>
                                                RWS.put oldState >> 
                                                return Nothing
                        in
                        foldr (\neighbour acc ->
                            acc >>= \res ->
                                case res of
                                    Just _  -> return res
                                    Nothing -> tryNeighbour neighbour
                            ) (return Nothing) neighbors

exampleGraph :: Graph
exampleGraph = Map.fromList
    [ ("start", ["room1", "room2"])
    , ("room1", ["start", "room3", "room4"])
    , ("room2", ["start", "room4"])
    , ("room3", ["room1", "room5"])
    , ("room4", ["room1", "room2"]) 
    , ("room5", ["room3", "finish", "room6"])
    , ("room6", ["room5"])
    , ("finish", ["room5"])
    ]

main :: IO ()
main = do
    let (result, log) = searchMaze exampleGraph "start" "finish"
    putStrLn "Movement log"
    mapM_ putStrLn log
    putStrLn "\nResult"
    case result of
        Nothing -> putStrLn "Path is not found."
        Just path -> putStrLn $ "The path found: " ++ show path