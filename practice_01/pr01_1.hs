-------------------------------------
-- Практические задание 1. Часть 1 --
-------------------------------------

module Pr01_1 where
    myFST :: (a, b, c) -> a
    myFST (a, b, c) = a

    mySND :: (a, b, c) -> b
    mySND (a, b, c) = b

    myTHRD :: (a, b, c) -> c
    myTHRD (a, b, c) = c

    myHead :: [a] -> a
    myHead (x:xs) = x

    myTail :: [a] -> [a]
    myTail (x:xs) =  xs

    myTake :: [a] -> Int -> [a]
    myTake _ 0 = []
    myTake [] _ = []
    myTake (x : xs) n = x : myTake xs (n-1)

    myDrop :: [a] -> Int -> [a]
    myDrop a 0 = a
    myDrop [] _ = []
    myDrop (x:xs) n = myDrop xs (n-1)

    myProduct :: [Int] -> Int
    myProduct [] = 1
    myProduct (x:xs) = x * myProduct xs 

    myZip :: [a] -> [b] -> [(a, b)]
    myZip [] _ = []
    myZip _ [] = []
    myZip (x:xs) (y:ys) = (x, y) :myZip xs ys

    myZip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
    myZip3 [] _ _ = []
    myZip3 _ [] _ = []
    myZip3 _ _ [] = []
    myZip3 (x:xs) (y:ys) (z:zs) = (x, y, z) :myZip3 xs ys zs

    myUnzip :: [(a, b)] -> ([a], [b])
    myUnzip [] = ([], [])
    myUnzip ((x, y) : tail) = (x : xs, y : ys)
        where (xs, ys) = myUnzip tail

    myUnzip1 :: [(a, b)] -> ([a], [b])
    myUnzip1 [] = ([], [])
    myUnzip1 ((x, y) : tail) = let(xs, ys) = myUnzip1 tail 
                               in
                                (x : xs, y : ys) 

    myFilter :: (a -> Bool) -> [a] -> [a]
    myFilter _ [] = []
    myFilter f (x:xs) = if f x
                        then x : myFilter f xs
                        else myFilter f xs

    myFilter1 :: (a -> Bool) -> [a] -> [a]
    myFilter1 _ [] = []
    myFilter1 f (x:xs)
        |f x = x : myFilter1 f xs
        |otherwise =  myFilter1 f xs

    myMap :: (a -> b) -> [a] -> [b]
    myMap _ [] = []
    myMap f (x:xs) = f x : myMap f xs

    myZipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
    myZipWith _ _ [] = []
    myZipWith _ [] _ = []
    myZipWith f (x:xs) (y:ys) = f x y : myZipWith f xs ys

    myZipWith3 :: (a -> a -> a) -> [a] -> [a] -> [a] -> [a]
    myZipWith3 _ [] _ _ = []
    myZipWith3 _ _ [] _ = []
    myZipWith3 _ _ _ [] = []
    myZipWith3 f (x:xs) (y:ys) (z:zs) = f (f x y) z : myZipWith3 f xs ys zs

    myAll :: (a -> Bool) -> [a] -> Bool
    myAll _ [] = True
    myAll f (x:xs) = if f x
                     then myAll f xs
                     else False            

    myAny :: (a -> Bool) -> [a] -> Bool
    myAny _ [] = False
    myAny f (x:xs) = if f x
                     then True
                     else myAny f xs 
    
    myComposition :: (b -> c) -> (a -> b) -> a -> c
    myComposition f g x = f (g x)
{-

++ Напишите реализацию функций myFST, mySND, myTHRD для кортежа (a,b,c)

Напишите реализацию стандартных функции для работы со списками:
++ myHead - определение (через сопоставление с образцом) функции отделения головы списка
++ myTail - функция отделения хвоста списка
++ myTake - взять первые n элементов списка
++ myDrop - отбросить первые n элементов списка
++ myProduct - перемножить все элементы списка

++ myZip - попарное объединение двух списков в список пар, длина итогового списка по длине самого короткого из входных списков 
myZip :: [a] -> [b] -> [(a, b)]
[1, 2, 3, 4] 
[5, 6, 7, 8, 9]
[(1, 5), (2, 6), (3, 7), (4, 8)]
myZip [] xs = []
myZip xs [] = []
myZip (x:xs) (y:ys) = (x, y) :myZip xs ys
++ myZip3 объединение трех списков в список троек
myZip :: [a] -> [b] -> [c] -> [(a, b, c)]
++ myUnzip - разделение списка пар на пару списков                      хотя бы 2 реализации.........

Напишите реализацию стандартных функции высшего порядка для работы со списками:
++ myFilter - применение предиката к каждому элементу списка (две реализации: с использованием охранных выражений и if-then-else)
++ myMap - применение функции одного аргумента к каждому элементу списка
myMap :: (a -> b) -< [a] -> [b]
myMap _ [] = []
myMap f (x:xs) = f x : myMap f xs
++ myZipWith - применение функции двух аргументов к двум спискам
myZipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
myZipWith _ _ [] = []
myZipWith _ [] _ = []
myZipWith f (x:xs) (y:ys) = f x y : myZipWith f xs ys
++ myZipWith3 - применение функции трех аргументов к трем спискам
++ myAll - проверяет удовлетворяют ли все элементы списка предикату
++ myAny - проверяет удовлетворяют ли хотя бы один элемент списка предикату
++ myComposition - композиция двух функций (.)

-}
