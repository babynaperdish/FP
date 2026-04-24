module Main where

import System.Environment (getArgs)
import System.Random (randomRIO)
import qualified Data.ByteString.Char8 as BC
import Control.Monad (foldM, when)
import Effects (replaceByte, sortSection)

randomReplaceByte :: BC.ByteString -> IO BC.ByteString 
randomReplaceByte bytes = do
    let bytesLength = BC.length bytes
    if bytesLength <= 0
        then return bytes
        else do
            location <- randomRIO (0, bytesLength - 1)
            chV <- randomRIO (0, 255)
            return (replaceByte location chV bytes)

randomSortSection :: BC.ByteString -> IO BC.ByteString 
randomSortSection bytes = do 
    let sectionSize = 20
    let bytesLength = BC.length bytes
    if bytesLength <= sectionSize
        then return bytes
        else do
            start <- randomRIO (0, bytesLength - sectionSize)
            return (sortSection start sectionSize bytes)

glitchActions :: [BC.ByteString -> IO BC.ByteString]
glitchActions = replicate 3 randomReplaceByte ++ replicate 4 randomSortSection

main :: IO ()
main = do
    args <- getArgs
    case args of
        [] -> do
            putStrLn "Error: file name not specified"
            putStrLn "Using: glitcher <file-name>"
        (fileName:_) -> do
            putStrLn $ "File processing: " ++ fileName
            
            imageFile <- BC.readFile fileName
            
            let steps = zip [1..] glitchActions
            
            finalBytes <- foldM 
                (\currentBytes (stepNumber, effect) -> do
                    putStrLn $ "Applying effect " ++ show stepNumber ++ 
                               " of " ++ show (length glitchActions)
                    
                    newBytes <- effect currentBytes
                    
                    let outputFile = "glitched_" ++ show stepNumber ++ "_" ++ fileName
                    BC.writeFile outputFile newBytes
                    putStrLn $ "  Saved: " ++ outputFile
                    
                    return newBytes
                ) 
                imageFile 
                steps
            
            putStrLn "Done!"