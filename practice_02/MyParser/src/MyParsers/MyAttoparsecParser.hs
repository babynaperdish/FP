module MyParsers.MyAttoparsecParser where

import MyTypes.MyMaybe
import Data.Attoparsec.Text (digit, Parser, char, choice, try, many1, parseOnly)
import Control.Applicative ((<|>))
import Data.Char(digitToInt)
import Data.Text (pack)

digits :: Parser Int
digits = (foldl (\x y -> x * 10 + y) 0 ) <$> many1 (digitToInt <$> digit)

finalMult :: Parser Int
finalMult = (*) <$> digits <* char '*' <*> digits

finalPlus :: Parser Int
finalPlus = (+) <$> digits <* char '+' <*> digits

plusOrMultAttoparsec :: Parser Int
plusOrMultAttoparsec = try finalPlus <|> finalMult

runParser :: Parser Int -> String -> MyMaybe Int
runParser parser input = case parseOnly parser (pack input) of
    Left _ -> MyNothing 
    Right x -> MyJust x
