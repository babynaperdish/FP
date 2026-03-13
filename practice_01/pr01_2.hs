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
    mySpan p xs = foldr func ([], []) xs
        where
        func x (true, false)
            | p x = (x: true, false)
            | otherwise = ([], x: true ++ false)  

    myMaybe :: b -> (a -> b) -> Maybe a -> b
    myMaybe y f Nothing = y
    myMaybe y f (Just x) = f x

    data MyList a = MyEmpty | MyCons a (MyList a) deriving Show

    myMap :: (a -> b) -> MyList a -> MyList b
    myMap _ MyEmpty         = MyEmpty
    myMap f (MyCons x xs) = MyCons (f x) (myMap f xs)

    myUnFoldr :: (b -> Maybe (a, b)) -> b -> [a]
    myUnFoldr f b = case f b of Nothing      -> []
                                Just (x, b') -> x : myUnFoldr f b'
    
    data Ingredients = Oil Int 
                    | Chocolate Int 
                    | Vanilla Int 
                    | Egg Int 
                    | Flour Int 
                    | Sugar Int 
                    | BakingPowder Int 
                    | FruitMixIngredients Int 
                    deriving Show
    data FillingMix = OilChocolateMix Int | VanillaMix Int | FruitFillingMix Int deriving Show
    data Dough = CakeDough Int deriving Show
    data CakeDough = ChocolateCakeDough Int | VanillaCakeDough Int | FruitCakeDough Int deriving Show
    data Cake = ChocolateCake Int | VanillaCake Int | FruitCake Int deriving Show
    data Action = Bake Int deriving Show

    type Recipe = (Ingredients, Ingredients, Ingredients, Ingredients, Ingredients, Ingredients, Ingredients)

    checkIngredients :: Ingredients -> Ingredients -> Either String FillingMix
    checkIngredients (Oil oilAmount) (Chocolate chocolateAmount) = 
        if oilAmount < 100
        then Left ("Oil: need 100, have " ++ show oilAmount ++ " (not enough)")
        else if chocolateAmount < 200
             then Left ("Chocolate: need 200, have " ++ show chocolateAmount ++ " (not enough)")
             else Right (OilChocolateMix (max oilAmount chocolateAmount))
    checkIngredients (Chocolate chocolateAmount) (Oil oilAmount) = 
        if oilAmount < 100
        then Left ("Oil: need 100, have " ++ show oilAmount ++ " (not enough)")
        else if chocolateAmount < 200
             then Left ("Chocolate: need 200, have " ++ show chocolateAmount ++ " (not enough)")
             else Right (OilChocolateMix (max oilAmount chocolateAmount))
    checkIngredients (Vanilla vanillaAmount) (Sugar sugarAmount) = 
        if vanillaAmount < 50
        then Left ("Vanilla: need 50, have " ++ show vanillaAmount ++ " (not enough)")
        else if sugarAmount < 100
             then Left ("Sugar for vanilla mix: need 100, have " ++ show sugarAmount ++ " (not enough)")
             else Right (VanillaMix (max vanillaAmount sugarAmount))
    checkIngredients (FruitMixIngredients fruitAmount) (Sugar sugarAmount) = 
        if fruitAmount < 150
        then Left ("Fruit mix: need 150, have " ++ show fruitAmount ++ " (not enough)")
        else if sugarAmount < 50
             then Left ("Sugar for fruit mix: need 50, have " ++ show sugarAmount ++ " (not enough)")
             else Right (FruitFillingMix (max fruitAmount sugarAmount))
    checkIngredients _ _ = Left "ERROR: missing required ingredients for mix"
    makeCakeMix :: Ingredients -> Ingredients -> Either String FillingMix
    makeCakeMix ing1 ing2 = checkIngredients ing1 ing2

    checkDoughIngredients :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Either String Dough
    checkDoughIngredients (Egg eggAmount) (Flour flourAmount) (Sugar sugarAmount) (BakingPowder bpAmount) =
        let errors = []
            errors' = if eggAmount < 8 then ("Egg: need 8, have " ++ show eggAmount ++ " (not enough)") : errors else errors
            errors'' = if flourAmount < 500 then ("Flour: need 500, have " ++ show flourAmount ++ " (not enough)") : errors' else errors'
            errors''' = if sugarAmount < 300 then ("Sugar: need 300, have " ++ show sugarAmount ++ " (not enough)") : errors'' else errors''
            errors'''' = if bpAmount < 10 then ("BakingPowder: need 10, have " ++ show bpAmount ++ " (not enough)") : errors''' else errors'''
        in if null errors''''
           then Right (CakeDough (max (max eggAmount flourAmount) (max sugarAmount bpAmount)))
           else Left (unlines (reverse errors''''))
    checkDoughIngredients _ _ _ _ = Left "ERROR: missing ingredients for dough"

    cakeDough :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Either String Dough
    cakeDough egg flour sugar bp = checkDoughIngredients egg flour sugar bp

    checkChocolateCakeDough :: Dough -> FillingMix -> Either String CakeDough
    checkChocolateCakeDough (CakeDough doughAmount) (OilChocolateMix mixAmount) =
        if doughAmount < 100
        then Left ("Dough: need 100, have " ++ show doughAmount ++ " (not enough)")
        else if mixAmount < 150
             then Left ("Chocolate mix: need 150, have " ++ show mixAmount ++ " (not enough)")
             else Right (ChocolateCakeDough (min doughAmount mixAmount))
    checkChocolateCakeDough _ _ = Left "ERROR: wrong mix type for chocolate cake"

    checkVanillaCakeDough :: Dough -> FillingMix -> Either String CakeDough
    checkVanillaCakeDough (CakeDough doughAmount) (VanillaMix mixAmount) =
        if doughAmount < 150
        then Left ("Dough: need 150, have " ++ show doughAmount ++ " (not enough)")
        else if mixAmount < 80
             then Left ("Vanilla mix: need 80, have " ++ show mixAmount ++ " (not enough)")
             else Right (VanillaCakeDough (min doughAmount mixAmount))
    checkVanillaCakeDough _ _ = Left "ERROR: wrong mix type for vanilla cake"

    checkFruitCakeDough :: Dough -> FillingMix -> Either String CakeDough
    checkFruitCakeDough (CakeDough doughAmount) (FruitFillingMix mixAmount) =
        if doughAmount < 120
        then Left ("Dough: need 120, have " ++ show doughAmount ++ " (not enough)")
        else if mixAmount < 100
             then Left ("Fruit mix: need 100, have " ++ show mixAmount ++ " (not enough)")
             else Right (FruitCakeDough (min doughAmount mixAmount))
    checkFruitCakeDough _ _ = Left "ERROR: wrong mix type for fruit cake"

    chocolateCake :: CakeDough -> Action -> Either String Cake
    chocolateCake (ChocolateCakeDough doughAmount) (Bake temp) =
        if temp < 180
        then Left ("Temperature: need at least 180, have " ++ show temp ++ " (too low)")
        else if temp > 220
             then Left ("Temperature: need at most 220, have " ++ show temp ++ " (too high)")
             else Right (ChocolateCake doughAmount)
    chocolateCake _ _ = Left "ERROR: invalid cake dough or action"

    vanillaCake :: CakeDough -> Action -> Either String Cake
    vanillaCake (VanillaCakeDough doughAmount) (Bake temp) =
        if temp < 170
        then Left ("Temperature: need at least 170, have " ++ show temp ++ " (too low)")
        else if temp > 200
             then Left ("Temperature: need at most 200, have " ++ show temp ++ " (too high)")
             else Right (VanillaCake doughAmount)
    vanillaCake _ _ = Left "ERROR: invalid cake dough or action"

    fruitCake :: CakeDough -> Action -> Either String Cake
    fruitCake (FruitCakeDough doughAmount) (Bake temp) =
        if temp < 160
        then Left ("Temperature: need at least 160, have " ++ show temp ++ " (too low)")
        else if temp > 190
             then Left ("Temperature: need at most 190, have " ++ show temp ++ " (too high)")
             else Right (FruitCake doughAmount)
    fruitCake _ _ = Left "ERROR: invalid cake dough or action"

    prepareChocolateCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareChocolateCake oil chocolate egg flour sugar bp action = do
        mix <- makeCakeMix oil chocolate
        dough <- cakeDough egg flour sugar bp
        cakeDough <- checkChocolateCakeDough dough mix
        chocolateCake cakeDough action

    prepareVanillaCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareVanillaCake vanilla sugar egg flour sugar2 bp action = do
        mix <- makeCakeMix vanilla sugar
        dough <- cakeDough egg flour sugar2 bp
        cakeDough <- checkVanillaCakeDough dough mix
        vanillaCake cakeDough action

    prepareFruitCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareFruitCake fruitMix sugar egg flour sugar2 bp action = do
        mix <- makeCakeMix fruitMix sugar
        dough <- cakeDough egg flour sugar2 bp
        cakeDough <- checkFruitCakeDough dough mix
        fruitCake cakeDough action

    chocolateCakeResult = prepareChocolateCake 
        (Oil 150) (Chocolate 250) (Egg 10) (Flour 600) (Sugar 350) (BakingPowder 20) (Bake 200)

    vanillaCakeResult = prepareVanillaCake 
        (Vanilla 80) (Sugar 120) (Egg 10) (Flour 600) (Sugar 350) (BakingPowder 20) (Bake 180)

    fruitCakeResult = prepareFruitCake 
        (FruitMixIngredients 200) (Sugar 70) (Egg 10) (Flour 600) (Sugar 350) (BakingPowder 20) (Bake 170)

    failedChocolateCake = prepareChocolateCake 
        (Oil 50) (Chocolate 100) (Egg 5) (Flour 200) (Sugar 100) (BakingPowder 5) (Bake 200)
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

++ Расширьте типы для выпекания тортов из материалов лекции:
    ++ Добавить возможность испечь не менее трех типов тортов
    ++ Контроль числа и объема используемых ингредиентов
    ++ Обработку недостатка или отсутствия ингредиентов



-}
