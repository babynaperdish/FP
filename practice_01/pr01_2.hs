-------------------------------------
-- Практические задание 1. Часть 2 --
-------------------------------------

module Pr01_2 where
    myZipSave :: [a] -> [b] -> ([(a, b)], [a], [b])
    myZipSave [] ys = ([], [], ys)
    myZipSave xs [] = ([], xs, [])
    myZipSave (x:xs) (y:ys) = let (pairs, tailX, tailY) = myZipSave xs ys
                              in ((x, y) : pairs, tailX, tailY)


    myUnzipSave :: ([(a, b)], [a], [b]) -> ([a], [b])
    myUnzipSave ([], [], ys) = ([], ys)
    myUnzipSave ([], xs, []) = (xs, [])
    myUnzipSave ((x, y) : pairs, tailX, tailY) = let (xs, ys) = myUnzipSave (pairs, tailX, tailY)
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
                    | Berry Int
                    | Egg Int
                    | Flour Int
                    | Sugar Int
                    | BakingPowder Int
                    | Cream Int
                    deriving Show
    data FillingMix = OilChocolateMix Int
                    | VanillaMix Int
                    | BerryMix Int
                    deriving Show
    data Dough = CakeDough Int deriving Show
    data CakeDough = ChocolateCakeDough Int
                    | VanillaCakeDough Int 
                    | BerryCakeDough Int
                    deriving Show
    data Cake = ChocolateCake Int
                | VanillaCake Int
                | BerryCake Int
                deriving Show
    data Action = Bake Int deriving Show

    checkMixIngredients :: Ingredients -> Ingredients -> Either String FillingMix
    checkMixIngredients (Oil oilAmount) (Chocolate chocolateAmount)
        | oilAmount < 100 = Left ("Oil: needed 100, have: " ++ show oilAmount ++ " (not enough).")
        | chocolateAmount < 200 = Left ("Chocolate: needed 200, have: " ++ show chocolateAmount ++ " (not enough).")
        | otherwise = Right (OilChocolateMix ((+) oilAmount chocolateAmount))

    checkMixIngredients (Vanilla vanillaAmount) (Cream creamAmount)
        | vanillaAmount < 50 = Left ("Vanilla: needed 50, have: " ++ show vanillaAmount ++ " (not enough).")
        | creamAmount < 300 = Left ("Cream: needed 300, have: " ++ show creamAmount ++ " (not enough).")
        | otherwise = Right (VanillaMix ((+) vanillaAmount creamAmount)) 
    
    checkMixIngredients (Berry berryAmount) (Cream creamAmount)
        | berryAmount < 200 = Left ("Berry: needed 200, have: " ++ show berryAmount ++ " (not enough).")
        | creamAmount < 300 = Left ("Cream: needed 300, have: " ++ show creamAmount ++ " (not enough).")
        | otherwise = Right (BerryMix ((+) berryAmount creamAmount))  

    checkDoughIngredients :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Either String Dough
    checkDoughIngredients (Egg eggAmount) (Flour flourAmount) (Sugar sugarAmount) (BakingPowder bpAmount)
        | eggAmount < 8 = Left ("Egg: need 8, have " ++ show eggAmount ++ " (not enough)")
        | flourAmount < 500 = Left ("Flour: need 500, have " ++ show flourAmount ++ " (not enough)")
        | sugarAmount < 300 = Left ("Sugar: need 300, have " ++ show sugarAmount ++ " (not enough)")
        | bpAmount < 10 = Left ("BakingPowder: need 10, have " ++ show bpAmount ++ " (not enough)")
        | otherwise = Right (CakeDough (myFoldr1 (+) [eggAmount * 50, flourAmount, sugarAmount, bpAmount]))

    checkCakeDoughIngredients :: Dough -> FillingMix -> CakeDough
    checkCakeDoughIngredients (CakeDough doughAmount) (OilChocolateMix mixAmount) = ChocolateCakeDough ((+) doughAmount mixAmount)
    checkCakeDoughIngredients (CakeDough doughAmount) (VanillaMix mixAmount) = VanillaCakeDough ((+) doughAmount mixAmount)
    checkCakeDoughIngredients (CakeDough doughAmount) (BerryMix mixAmount) = BerryCakeDough ((+) doughAmount mixAmount)

    checkCake :: CakeDough -> Action -> Either String Cake
    checkCake (ChocolateCakeDough cakeDoughAmount) (Bake bakeTemperature) 
        | bakeTemperature < 200 = Left ("Temperature: needed from 200 to 210, have " ++ show bakeTemperature ++ " (not enough).")
        | bakeTemperature > 210 = Left ("Temperature: needed from 200 to 210, have " ++ show bakeTemperature ++ " (too much).")
        | otherwise = Right (ChocolateCake cakeDoughAmount)

    checkCake (VanillaCakeDough cakeDoughAmount) (Bake bakeTemperature) 
        | bakeTemperature < 190 = Left ("Temperature: needed from 190 to 200, have " ++ show bakeTemperature ++ " (not enough).")
        | bakeTemperature > 200 = Left ("Temperature: needed from 190 to 200, have " ++ show bakeTemperature ++ " (too much).")
        | otherwise = Right (VanillaCake cakeDoughAmount)

    checkCake (BerryCakeDough cakeDoughAmount) (Bake bakeTemperature) 
        | bakeTemperature < 210 = Left ("Temperature: needed from 210 to 220, have " ++ show bakeTemperature ++ " (not enough).")
        | bakeTemperature > 220 = Left ("Temperature: needed from 210 to 220, have " ++ show bakeTemperature ++ " (too much).")
        | otherwise = Right (BerryCake cakeDoughAmount)

    prepareChocolateCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareChocolateCake oil chocolate egg flour sugar bp action =
        case checkMixIngredients oil chocolate of
            Left err -> Left err
            Right mix ->
                case checkDoughIngredients egg flour sugar bp of
                    Left err -> Left err
                    Right dough -> 
                        let cakeDough = checkCakeDoughIngredients dough mix
                        in checkCake cakeDough action
    prepareVanillaCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareVanillaCake vanilla cream egg flour sugar bp action =
        case checkMixIngredients vanilla cream of
            Left err -> Left err
            Right mix ->
                case checkDoughIngredients egg flour sugar bp of
                    Left err -> Left err
                    Right dough -> 
                        let cakeDough = checkCakeDoughIngredients dough mix
                        in checkCake cakeDough action

    prepareBerryCake :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Ingredients -> Action -> Either String Cake
    prepareBerryCake berry cream egg flour sugar bp action =
        case checkMixIngredients berry cream of
            Left err -> Left err
            Right mix ->
                case checkDoughIngredients egg flour sugar bp of
                    Left err -> Left err
                    Right dough -> 
                        let cakeDough = checkCakeDoughIngredients dough mix
                        in checkCake cakeDough action
 
    chocolateSuccess = prepareChocolateCake (Oil 150) (Chocolate 250) (Egg 10) (Flour 600) (Sugar 350) (BakingPowder 20) (Bake 205)
    chocolateFailOil = prepareChocolateCake (Oil 50) (Chocolate 250) (Egg 10) (Flour 600) (Sugar 350) (BakingPowder 20) (Bake 205)
    vanillaSuccess = prepareVanillaCake (Vanilla 80) (Cream 400) (Egg 12) (Flour 550) (Sugar 350) (BakingPowder 15) (Bake 195)
    vanillaFailTemp = prepareVanillaCake (Vanilla 80) (Cream 400) (Egg 12) (Flour 550) (Sugar 350) (BakingPowder 15) (Bake 210)
    berrySuccess = prepareBerryCake (Berry 250) (Cream 350) (Egg 9) (Flour 600) (Sugar 320) (BakingPowder 12) (Bake 215)
    berryFailFlour = prepareBerryCake (Berry 250) (Cream 350) (Egg 9) (Flour 300) (Sugar 320) (BakingPowder 12) (Bake 215)

    f :: (a -> b) -> (c -> d) -> [Either a c] -> [Either b d] 
    f _ _ [] = []
    f g h (Left x : xs) = Left(g x) : f g h xs
    f g h (Right x : xs) = Right(h x) : f g h xs

    f' :: Maybe (a -> b -> c) -> [Maybe (a, b)] -> [Maybe c]
    -- если функции нет то забиваем nothing того же размера
    f' _ [] = []
    f' Nothing (_ : xs) = Nothing : f' Nothing xs
    f' (Just f) (Nothing : xs) = Nothing : f' (Just f) xs
    f' (Just f) (Just (x, y) : xs) = Just (f x y) : f' (Just f) xs
 
    -- Функции, которые описывают процесс приготовления  частей торта
 {-   makeCakeMix :: Ingredients -> Ingredients -> FillingMix
    makeCakeMix Oil Chocolate = OilChocolateMix
    makeCakeMix Chocolate Oil = OilChocolateMix
    -- ...

    cakeDough :: Ingredients -> Ingredients -> Ingredients -> Ingredients -> Dough
    cakeDough Egg Flour Sugar BakingPowder = CakeDough
    -- ...

    chocolateCakeDough :: Dough -> FillingMix -> CakeDough
    chocolateCakeDough CakeDough OilChocolateMix = ChocolateCakeDough
    -- ...

    chocolateCake :: CakeDough -> Action -> Cake
    chocolateCake ChocolateCakeDough Bake = ChocolateCake
    -- ...

    -- Промежуточные стадии приготовления торта:
    myDough = cakeDough Egg Flour Sugar BakingPowder
    notMyDough = cakeDough Egg Egg Egg Egg -- ! не работает
    myMix = makeCakeMix Oil Chocolate
    myCakeDough = chocolateCakeDough myDough myMix
    -- Финальный торт:
    myCake = chocolateCake myCakeDough Bake
    -}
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
