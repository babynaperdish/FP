-- Foldable, Semigroup, Functor и Applicative (*)

{-# LANGUAGE InstanceSigs #-}

module MyTypes.MyEither where

import qualified Data.Foldable as FU
import qualified Data.Semigroup as S

data MyEither err a = MyLeft err
                | MyRight a 
                deriving (Show, Read, Eq)

instance Functor (MyEither err) where
    fmap :: (a -> b) -> MyEither err a -> MyEither err b
    fmap _ (MyLeft err) = MyLeft err
    fmap f (MyRight x) = MyRight (f x)

instance FU.Foldable (MyEither err) where 
    foldMap :: (Monoid m) => (a -> m) -> MyEither err a -> m
    foldMap _ (MyLeft err) = mempty 
    foldMap f (MyRight x) = f x

instance Applicative (MyEither err) where 
    pure :: a -> MyEither err a 
    pure x = MyRight x

    liftA2 :: (a -> b -> c) -> MyEither err a -> MyEither err b -> MyEither err c 
    liftA2 f (MyRight x) (MyRight y) = MyRight (f x y)
    liftA2 _ (MyLeft err) _ = MyLeft err
    liftA2 _ _ (MyLeft err) = MyLeft err
   
instance Semigroup a => Semigroup (MyEither err a) where
    (<>) :: MyEither err a -> MyEither err a -> MyEither err a 
    (<>) (MyRight x) (MyRight y) = MyRight (x <> y)
    (<>) (MyRight x) (MyLeft _) = MyRight x
    (<>) (MyLeft _) (MyRight x) = MyRight x
    (<>) (MyLeft _) (MyLeft y) = MyLeft y

{-
- fold, foldMap, foldr -- Foldable

>> import qualified Data.Foldable as FU
>> ghci> let right1 = MyRight 13 :: MyEither String Int
>> ghci> let left11 = MyLeft "Error"  :: MyEither String Int
>> ghci> foldMap show right1
>> "13"
>> ghci> foldMap show left11
>> ""

>> ghci> FU.fold (MyRight [1,2,3] :: MyEither String [Int])
>> [1,2,3]
>>ghci> FU.fold (MyLeft "Oh no no Mister Fish" :: MyEither String [Int])
>>[]

>> ghci> foldr (+) 13 right1
>> 26
>> ghci> foldr (+) 13 left11
>> fo13


- (<>), sconcat, stimes -- Semigroup

>> ghci> (<>) (MyRight "123") (MyLeft "Error")
>> MyRight "123"
>> ghci> (<>) (MyLeft "123") (MyLeft "Error")
>> MyLeft "Error"
>> ghci> (<>) (MyLeft "123") (MyLeft "Error")
>> MyRight "123Error"

>> import qualified Data.Semigroup as S
>> import qualified Data.List.NonEmpty as NE
>> ghci> S.sconcat $ (MyRight "AB") NE.:| [MyRight "CDE", MyRight "FG"]
>> MyRight "ABCDEFG"
>> ghci> S.sconcat $ (MyRight "AB") NE.:| [MyRight "CDE", MyLeft "FG"] 
>> MyRight "ABCDE"

>> ghci> S.stimes 5 (MyRight "2 ")
>> MyRight "2 2 2 2 2 "

- fmap, (<$) -- Functor

>> ghci> fmap ("Hello " ++) (MyRight "World!")
>> MyRight "Hello World!"

>> ghci> (<$) ("d") (MyLeft "Error")
>> MyLeft "Error"
>> ghci> (<$) ("d") (MyRight "я хочу роллы....")
>> MyRight "d"

- pure, (<*>), liftA2, (*>), (<*) -- Applicative

>> ghci> pure "i really want to eat a philadelphia roll.... and a bigmac...." :: MyEither String String
>> MyRight "i really want to eat a philadelphia roll.... and a bigmac...."

>> ghci> liftA2 (*) (MyRight 2) (MyRight 5)
>> MyRight 10

>> ghci> (<*) (MyLeft "BigMac") (MyRight "philadelphia")
>> MyLeft "BigMac"

>> ghci> (<*) (MyRight "BigMac") (MyRight "philadelphia")
>> MyRight "BigMac"

>> ghci> (*>) (MyLeft "BigMac") (MyRight "philadelphia")
>> MyLeft "BigMac"

>> ghci> (*>) (MyRight "BigMac") (MyRight "philadelphia")
>> MyRight "philadelphia"


-}