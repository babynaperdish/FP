module MyParsers.MyParsecParser where 

import Text.Parsec(digit, char, (<|>), many1, try, parse)
import Text.Parsec.String (Parser)
import Data.Char (digitToInt)
import MyTypes.MyMaybe

digits :: Parser Int
digits =  (foldl (\x y -> x * 10 + y) 0 ) <$> many1 (digitToInt <$> digit)

finalMult :: Parser Int
finalMult = (*) <$> digits <* char '*' <*> digits

finalPlus :: Parser Int
finalPlus = (+) <$> digits <* char '+' <*> digits

plusOrMultParsec :: Parser Int
plusOrMultParsec = try finalMult <|> finalPlus

runParser :: Parser Int -> String -> MyMaybe Int
runParser parser input = case parse parser "" input of
    Left _ -> MyNothing 
    Right x -> MyJust x

