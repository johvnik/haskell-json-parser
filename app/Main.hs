module Main where

import Data.Char
import Control.Applicative

--- Types
data JsonValue
    = JsonNull
    | JsonBool Bool
    | JsonNumber Integer -- NOTE: no support for floats
    | JsonString String
    | JsonArray [JsonValue]
    | JsonObject [(String, JsonValue)] -- NOTE: not using map rn
    deriving (Show, Eq)

-- NOTE: no proper error reporting
newtype Parser a = Parser {
  runParser :: String -> Maybe (String, a)
}
--- End Types

--- Parser instances
instance Functor Parser where
  fmap f (Parser p) =
    Parser $ \input -> do
      (input', x) <- p input
      Just (input', f x)

-- If we apply `map charP "somestring"`
-- We have a list of parsers.
-- ie: map charP "somestring" :: [Parser Char] 
-- So we have a list (string) of Parsers, but what we want is a Parser of lists (strings).
-- That is we want [Parser Char] -> Parser [Char]
instance Applicative Parser where
  pure p = Parser $ \input -> Just (input, p)
  Parser p1 <*> Parser p2 =
    Parser $ \input -> do
      (input', f) <- p1 input
      (input'', a) <- p2 input'
      Just (input'', f a)

instance Alternative Parser where
  empty = Parser $ \_ -> Nothing
  Parser p1 <|> Parser p2 =
    Parser $ \input ->
      p1 input <|> p2 input
--- End Parser instances

charP :: Char -> Parser Char
charP x = Parser f
  where
    f (y:ys)
      | y == x    = Just (ys, x)
      | otherwise = Nothing
    f [] = Nothing

stringP :: String -> Parser String
stringP input = sequenceA $ map charP input

jsonNull :: Parser JsonValue
jsonNull = (\_ -> JsonNull) <$> stringP "null"

jsonBool :: Parser JsonValue
jsonBool = f <$> (stringP "true" <|> stringP "false")
  where
    f "true"  = JsonBool True
    f "false" = JsonBool False
    f _       = undefined -- NOTE: this should never happen

spanP :: (Char -> Bool) -> Parser String
spanP f = Parser $ \input ->
  let (tokens, rest) = span f input 
  in Just (rest, tokens)

notEmpty :: Parser [a] -> Parser [a]
notEmpty (Parser p) =
  Parser $ \input -> do
    (input', xs) <- p input
    if null xs
    then Nothing
    else Just (input', xs)

jsonNumber :: Parser JsonValue
jsonNumber = f <$> notEmpty (spanP isDigit)
  where f ds = JsonNumber (read ds)

-- NOTE: no escape support
stringLiteral :: Parser String
stringLiteral = spanP (/= '"')

jsonString :: Parser JsonValue
jsonString = JsonString <$> (charP '"' *> stringLiteral <* charP '"')

jsonValue :: Parser JsonValue
jsonValue = jsonNull <|> jsonBool <|> jsonNumber

main :: IO ()
main = putStrLn "Hello, Haskell!"



