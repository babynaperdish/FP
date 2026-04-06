{-# OPTIONS_GHC -Wno-missing-export-lists -Wno-unused-imports #-} -- промт "как убрать такие предупреждения? (список предупреждения)"
module Main where

import MyTypes.MyTree
import MyTypes.MyMaybe
import MyTypes.MyEither
import MyParsers.MyMaybeParser as M
import MyParsers.MyParsecParser as P
import MyParsers.MyAttoparsecParser as A

main :: IO ()
main = do
    putStrLn "MyParser:"
    putStrLn $ show (M.runParser M.plusOrMult "12*345dsf")
    putStrLn $ show (M.runParser M.plusOrMult "12+345dsf")

    putStrLn "Parsec:"
    putStrLn $ show (P.runParser P.plusOrMultParsec "12*345dsf")
    putStrLn $ show (P.runParser P.plusOrMultParsec "12+345dsf")

    putStrLn "Attoparsec:"
    putStrLn $ show (A.runParser A.plusOrMultAttoparsec "12*345dsf")
    putStrLn $ show (A.runParser A.plusOrMultAttoparsec "12+345dsf")