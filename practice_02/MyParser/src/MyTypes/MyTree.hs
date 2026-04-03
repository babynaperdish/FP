{-# LANGUAGE InstanceSigs #-}

module MyTypes.MyTree where

import qualified Data.Foldable as FU
import Data.Monoid as M

data MyTree a = Leaf a 
            | Node a (MyTree a) (MyTree a)
            deriving (Show, Read, Eq)

instance Functor MyTree where
    fmap :: (a -> b) -> MyTree a -> MyTree b
    fmap f (Leaf x) = Leaf (f x)
    fmap f (Node x left right) = Node (f x) (fmap f left) (fmap f right)

instance FU.Foldable MyTree where
    foldMap :: (Monoid m) => (a -> m) -> MyTree a -> m
    foldMap f (Leaf x) = f x
    foldMap f (Node x left right) = f x <> foldMap f left <> foldMap f right

instance Applicative MyTree where
    pure :: a -> MyTree a 
    pure x = Node x (Leaf x) (Leaf x)

    (<*>) :: MyTree (a -> b) -> MyTree a -> MyTree b
    (Leaf f) <*> (Leaf x) = Leaf (f x)
    (Leaf f) <*> (Node x left right) = Node (f x) ((Leaf f) <*> left) ((Leaf f) <*> right)
    (Node f fLeft fRight) <*> (Leaf x) = Node (f x) (fLeft <*> Leaf x) (fRight <*> Leaf x)
    (Node f fLeft fRight) <*> (Node x left right) = Node (f x) (fLeft <*> left) (fRight <*> right)

{-
- fold, foldMap, foldr -- Foldable

>> import qualified Data.Foldable as FU
>> import Data.Monoid as M
>> ghci> FU.fold (fmap M.Sum (Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6)))
>> Sum {getSum = 19}

>> ghci> FU.foldMap id (Node "5" (Node "3" (Leaf "1") (Leaf "4")) (Leaf "6"))
>> "53146"

>> ghci> foldr (-) 0 (Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6))
>> 5

- fmap, (<$) -- Functor

>> ghci> fmap (*2) (Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6))
>> Node 10 (Node 6 (Leaf 2) (Leaf 8)) (Leaf 12)

>> ghci> (<$) (2) (Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6)) 
>> Node 2 (Node 2 (Leaf 2) (Leaf 2)) (Leaf 2)

- pure, (<*>), liftA2, (*>), (<*) -- Applicative

>> ghci> pure 2 :: MyTree Int
>> Node 2 (Leaf 2) (Leaf 2)

>> (Node (+2) (Leaf (+1)) (Leaf (*2))) <*> (Node 5 (Node 3 (Leaf 1) (Leaf 4)) (Leaf 6)) :: MyTree Int
>> Node 7 (Node 4 (Leaf 2) (Leaf 5)) (Leaf 12)

>> ghci> liftA2 (+) (Node 7 (Leaf 2) (Leaf 12)) (Node 5 (Leaf 1) (Leaf 2))                  
>> Node 12 (Leaf 3) (Leaf 14)

>> ghci> (*>) (Leaf 5) (Node 6 (Leaf 3) (Leaf 1))
>> Node 6 (Leaf 3) (Leaf 1)

>> ghci> (*>) (Node 6 (Leaf 3) (Leaf 1)) (Leaf 4)
>> Node 4 (Leaf 4) (Leaf 4)

>> ghci> (<*) (Leaf 5) (Node 6 (Leaf 3) (Leaf 1))
>> Node 5 (Leaf 5) (Leaf 5)

>> ghci> (<*) (Node 6 (Leaf 3) (Leaf 1)) (Leaf 5)
>> Node 6 (Leaf 3) (Leaf 1)
-}