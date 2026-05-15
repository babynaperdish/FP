module Main where

import Test.QuickCheck
import Lib

genWord :: Gen String
genWord = listOf1 (elements ['a'..'z'])

genSentence :: Gen String
genSentence = do
    wordsList <- listOf1 genWord
    return $ unwords wordsList

prop_addMod_sum :: Int -> Int -> Positive Int -> Bool
prop_addMod_sum x y (Positive m) = addMod x y m == (x+y) `mod` m

prop_addMod_zero :: Int -> Positive Int -> Bool
prop_addMod_zero x (Positive m) = addMod x 0 m == x `mod` m 

prop_addMod_com :: Int -> Int -> Positive Int -> Bool
prop_addMod_com x y (Positive m) = addMod x y m ==  addMod y x m

prop_reverseWords_zero :: Bool
prop_reverseWords_zero = reverseWords "" == ""

prop_reverseWords_one :: Property
prop_reverseWords_one = forAll genWord $ \ word -> reverseWords word == word

prop_reverseWords_alot :: Property
prop_reverseWords_alot = forAll genSentence $ \sentence ->
    let wordsList = words sentence
    in reverseWords sentence == unwords (reverse wordsList)

prop_reverseWords_back :: Property
prop_reverseWords_back = forAll genSentence $ \sentence -> reverseWords (reverseWords sentence) == sentence


main :: IO ()
main = do
    putStrLn "тестировочка addMod"
    quickCheck $ verbose prop_addMod_sum
    quickCheck $ verbose prop_addMod_zero
    quickCheck $ verbose prop_addMod_com
    
    putStrLn "\nтестировочка reverseWords"
    quickCheck $ verbose prop_reverseWords_zero
    quickCheck $ verbose prop_reverseWords_one
    quickCheck $ verbose prop_reverseWords_alot
    quickCheck $ verbose prop_reverseWords_back
    
    putStrLn "\nвсе тесты пройдены"