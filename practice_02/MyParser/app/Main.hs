module Main where

import MyTypes.MyTree
import MyTypes.MyMaybe
import MyTypes.MyEither

main :: IO ()
main = do
    let tree = Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6)
    print tree
    print (fmap (*2) tree)