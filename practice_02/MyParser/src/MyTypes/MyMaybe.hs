--Foldable, Semigroup, Monoid, Functor и Applicative
{-# LANGUAGE InstanceSigs #-}

module MyTypes.MyMaybe where

import Prelude hiding (Maybe(..), Nothing, Just)
import qualified Data.Foldable as FU
import qualified Data.Monoid as M
import qualified Data.Semigroup as S
import qualified Data.List.NonEmpty as NE

data MyMaybe a = MyNothing
            | MyJust a
            deriving (Show, Read, Eq)

instance Functor MyMaybe where
    fmap :: (a -> b) -> MyMaybe a -> MyMaybe b
    fmap _ MyNothing = MyNothing
    fmap f (MyJust x) = MyJust $ f x

instance FU.Foldable MyMaybe where
    foldMap :: Monoid m => (a -> m) -> MyMaybe a -> m 
    foldMap _ MyNothing = mempty
    foldMap f (MyJust x) = f x

instance Applicative MyMaybe where
    pure :: a -> MyMaybe a
    pure x = MyJust x

    liftA2 :: (a -> b -> c) -> MyMaybe a -> MyMaybe b -> MyMaybe c
    liftA2 f (MyJust x) (MyJust y) = MyJust(f x y) 
    liftA2 _ _ _ = MyNothing

instance Semigroup a => Semigroup (MyMaybe a) where
    (<>) :: MyMaybe a -> MyMaybe a -> MyMaybe a 
    (<>) MyNothing x = x 
    (<>) x MyNothing = x 
    (<>) (MyJust x) (MyJust y) = MyJust (x <> y)

instance Semigroup a => M.Monoid (MyMaybe a) where
    mempty :: MyMaybe a 
    mempty = MyNothing

    mconcat :: [MyMaybe a] -> MyMaybe a 
    mconcat = foldr mappend mempty

{-
- fold, foldMap, foldr -- Foldable

>> import qualified Data.Foldable as FU
>> let strings = [MyJust "Hello ", MyJust "World", MyNothing]
>> ghci> FU.fold strings
>> MyJust "Hello World"

>> ghci> FU.foldMap id strings
>> MyJust "Hello World"

>> ghci> let list = [MyNothing, MyJust "Hello", MyJust "World"]
>> ghci> FU.foldr (:) [MyNothing] list
>> [MyNothing,MyJust 1,MyJust 2,MyNothing]

- (<>), sconcat, stimes -- Semigroup

>> ghci> (<>) (MyJust "1") (MyNothing)
>> MyJust "1"

>> import qualified Data.Semigroup as S
>> import qualified Data.List.NonEmpty as NE
>> ghci> S.sconcat $ (MyJust "AB") NE.:| [MyJust "CDE", MyJust "FG"]
>> MyJust "ABCDEFG"

>> S.stimes 5 (MyJust "12")
>> MyJust "1212121212"

>> S.stimes 5 (MyNothing) 
>> MyNothing

- mappend, mconcat -- Monoid

>> ghci> M.mappend (MyJust "6") M.mempty
>> Just "6"

>> ghci> M.mappend (MyJust "6") (MyJust "4")
>> Just "64"

>> ghci> M.mappend (MyJust "6") (MyNothing) 
>> Just "6"

>> ghci> M.mconcat [MyJust "5", M.mempty, MyNothing, MyJust "6"]
>> MyJust "56"

- fmap, (<$) -- Functor

>> ghci> fmap ( "Hello " ++) (MyJust "World!")      
MyJust "Hello World!"

>> ghci> (<$) ("d") (MyJust "abc") 
>> MyJust "d"

- pure, (<*>), liftA2, (*>), (<*) -- Applicative

>> ghci> pure "Hi" :: MyMaybe String
>> MyJust "Hi"

>> MyJust (+5) <*> MyJust 6
>> MyJust 11

>> ghci> liftA2 (*) (MyJust 3) (MyJust 4)
>> MyJust 12

>> ghci> (<*) MyNothing (MyJust 5)
>> MyNothing

>> ghci> (*>) MyNothing (MyJust 5) 
>> MyNothing
-}