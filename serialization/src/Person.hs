module Person
  ( Person(..)
  , p1
  , renderFields
  , parseFields
  , quote
  , unquote
  ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Text.Read (readMaybe)

-- Часть 1, пункт 1: тип с именованными полями и автоматическим Eq, Show, Read
data Person = Person
  { name   :: String
  , age    :: Int
  , weight :: Double
  } deriving (Eq, Show, Read)

-- Часть 1, пункт 2: конкретный персонаж
p1 :: Person
p1 = Person { name = "Winnie the Pooh", age = 7, weight = 20.5 }

-- ---------------------------------------------------------------
-- Часть 2: формат из трёх строк  «поле = значение»
-- ---------------------------------------------------------------

-- Запись в текст:
--   name = "Winnie the Pooh"
--   age = 7
--   weight = 20.5
renderFields :: Person -> String
renderFields p = unlines
  [ "name = "   ++ quote (name p)
  , "age = "    ++ show (age p)
  , "weight = " ++ show (weight p)
  ]

-- Строка в кавычках. Экранируются только кавычка, обратный слэш и переводы
-- строк, поэтому русские буквы остаются читаемыми.
quote :: String -> String
quote s = '"' : concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc c    = [c]

-- Обратная операция. Nothing, если строка не в кавычках или экранирование неверно.
unquote :: String -> Maybe String
unquote ('"' : rest) = go rest
  where
    go "\""            = Just ""          -- последняя кавычка: конец строки
    go ('"' : _)       = Nothing          -- неэкранированная кавычка в середине
    go ('\\' : c : cs) = do
      d <- unesc c
      (d :) <$> go cs
    go (c : cs)        = (c :) <$> go cs
    go []              = Nothing          -- нет закрывающей кавычки
    unesc '"'  = Just '"'
    unesc '\\' = Just '\\'
    unesc 'n'  = Just '\n'
    unesc 'r'  = Just '\r'
    unesc _    = Nothing
unquote _ = Nothing

-- Разбор текста. Поля могут идти в любом порядке, вокруг '=' допустимы
-- пробелы, пустые строки игнорируются, \r\n не мешает.
-- Left с понятным сообщением: нет '=', неизвестное, повторяющееся или
-- пропущенное поле, значение нельзя разобрать.
parseFields :: String -> Either String Person
parseFields txt = parseLines txt >>= build

parseLines :: String -> Either String [(String, String)]
parseLines txt = mapM parseLine
  [ (n, l) | (n, l) <- zip [1 :: Int ..] (lines txt), not (all isSpace l) ]

-- делим по ПЕРВОМУ '=': в значении (например, в имени) знак '=' допустим
parseLine :: (Int, String) -> Either String (String, String)
parseLine (n, l) = case break (== '=') l of
  (_, [])    -> Left ("строка " ++ show n ++ ": нет знака '='")
  (k, _ : v) -> Right (trim k, trim v)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

build :: [(String, String)] -> Either String Person
build kvs = do
  mapM_ checkKnown keys
  mapM_ checkUnique (zip [0 :: Int ..] keys)
  nv <- field "name"
  nm <- maybe (Left ("поле name: ожидается строка в кавычках, получено " ++ nv))
              Right (parseName nv)
  ag <- num "age"
  wt <- num "weight"
  return (Person nm ag wt)
  where
    keys = map fst kvs
    checkKnown k
      | k `elem` ["name", "age", "weight"] = Right ()
      | otherwise                          = Left ("неизвестное поле: " ++ k)
    checkUnique (i, k)
      | k `elem` take i keys = Left ("поле повторяется: " ++ k)
      | otherwise            = Right ()
    field k = maybe (Left ("нет поля: " ++ k)) Right (lookup k kvs)
    num :: Read a => String -> Either String a
    num k = do
      v <- field k
      maybe (Left ("поле " ++ k ++ ": не удалось разобрать число: " ++ v))
            Right (readMaybe v)

-- сначала наш формат кавычек, затем обычный синтаксис Haskell (например "\1042")
parseName :: String -> Maybe String
parseName v = case unquote v of
  Just s  -> Just s
  Nothing -> readMaybe v
