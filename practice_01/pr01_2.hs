-------------------------------------
-- Практические задание 1. Часть 2 --
-------------------------------------

module Pr01_2 where
    myZipSave :: [a] -> [b] -> ([(a, b)], [a], [b])
    myZipSave [] ys = ([], [], ys)
    myZipSave xs [] = ([], xs, [])
    myZipSave (x:xs) (y:ys) = let (pairs, tailX, tailY) = myZipSave xs ys
                              in
                             ( (x, y) : pairs, tailX, tailY)


    myUnzipSave :: [(a, b)] -> [a] -> [b] -> ([a], [b])
    myUnzipSave [] [] ys = ([], ys)
    myUnzipSave [] xs [] = (xs, [])
    myUnzipSave ((x, y) : pairs) tailX tailY = let (xs, ys) = myUnzipSave pairs tailX tailY
                                               in (x:xs, y:ys)

    myReverse :: [a] -> [a]
    myReverse = foldr (\x xs -> xs ++ [x]) []

    myFoldl1 :: (a -> a -> a) -> [a] -> a
    myFoldl1 f (x:xs) = if null xs then x 
                                    else myFoldl1 f ((f x (head xs)) : tail xs)

    myFoldr1 :: (a -> a -> a) -> [a] -> a 
    myFoldr1 f (x:xs) = if null xs then x
                                    else f x (myFoldr1 f xs)

    myTakeWhile :: (a -> Bool) -> [a] -> [a]
    myTakeWhile p = foldr(\x xs -> if p x then x : xs else[]) []

    mySpan :: (a -> Bool) -> [a] -> ([a], [a])
    mySpan p = foldr (\x (ys, zs) -> if p x && null zs then (x:ys, zs) else (ys, x:zs)) ([], [])
    
    myMaybe :: b -> (a -> b) -> Maybe a -> b
    myMaybe y f Nothing = y
    myMaybe y f (Just x) = f x

    data MyList a = MyEmpty | MyCons a (MyList a) deriving Show
    myMap :: (a -> b) -> MyList a -> MyList b
    myMap _ MyEmpty         = MyEmpty
    myMap f (MyCons x xs) = MyCons (f x) (myMap f xs)

    myUnFoldr :: (b -> Maybe (a, b)) -> b -> [a]
    myUnFoldr f b =
    case f b of
        Nothing      -> []
        Just (x, b') -> x : myUnFoldr f b'

{-
Напишите реализацию функций:
++ myZipSave - попарное объединение двух списков в список пар и сохранение хвоста более длинного списка 
++ myUnzipSave - разделение списка пар на пару списков с восстановлением более длинного списка если исходные списки были разного размера
++ myReverse - разворот списка с использованием сверток
++ myFoldl1 - левая свертка для не пустых списков (без инициирующего значения)
++ myFoldr1 - правая свертка для не пустых списков (без инициирующего значения)
++ myTakeWhile - реализовать с использованием сверток
++ mySpan - реализовать с использованием сверток
++ myMaybe - обработка возможно отсутствующего значения или возвращение значение по умолчанию (maybe)
++ myMap - реализуйте функцию map с использованием типа MyList из материалов лекции
++ myUnFoldr - развертка (операция обратная к свертке)

-- Расширьте типы для выпекания тортов из материалов лекции:
    -- Добавить возможность испечь не менее трех типов тортов
    -- Контроль числа и объема используемых ингредиентов
    -- Обработку недостатка или отсутствия ингредиентов

-}
