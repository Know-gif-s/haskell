module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.IO (hClose, openTempFile)
import Text.Read (readMaybe)

import FileIO
import Person

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check label expected actual
  | expected == actual = putStrLn ("ok   " ++ label) >> return True
  | otherwise = do
      putStrLn ("FAIL " ++ label)
      putStrLn ("  ожидалось: " ++ show expected)
      putStrLn ("  получено:  " ++ show actual)
      return False

testFiles :: IO [Bool]
testFiles = do
  tmp <- getTemporaryDirectory
  (f1, h1) <- openTempFile tmp "show.txt"
  hClose h1
  (f2, h2) <- openTempFile tmp "fields.txt"
  hClose h2
  let pc = Person "Винни-Пух" 7 20.5
  writeUtf8 f1 (show pc ++ "\n")
  writeUtf8 f2 (renderFields pc)
  s1 <- readUtf8 f1
  s2 <- readUtf8 f2
  mapM_ removeFile [f1, f2]
  a <- check "файл: show -> read (кириллица)" (Just pc) (readMaybe s1)
  b <- check "файл: поля -> parseFields (кириллица)" (Right pc) (parseFields s2)
  return [a, b]

main :: IO ()
main = do
  results <- sequence
    -- часть 1
    [ check "show p1"
        "Person {name = \"Winnie the Pooh\", age = 7, weight = 20.5}" (show p1)
    , check "read (show p1) == p1" (Just p1) (readMaybe (show p1))
    , check "read (show p) для кириллицы и спецсимволов"
        (Just (Person "Вин\"ни\\\nПух" (-3) (-0.1)))
        (readMaybe (show (Person "Вин\"ни\\\nПух" (-3) (-0.1))))
    , check "read мусора -> Nothing" (Nothing :: Maybe Person) (readMaybe "мусор")
    -- часть 2: запись
    , check "renderFields p1"
        "name = \"Winnie the Pooh\"\nage = 7\nweight = 20.5\n" (renderFields p1)
    -- часть 2: чтение
    , check "parseFields (renderFields p1)" (Right p1) (parseFields (renderFields p1))
    , check "любой порядок полей" (Right p1)
        (parseFields "weight = 20.5\nname = \"Winnie the Pooh\"\nage = 7")
    , check "пробелы, пустые строки, CRLF" (Right (Person "Винни" 7 20))
        (parseFields "  age=7 \r\n\r\nname =   \"Винни\"\r\nweight= 20\r\n")
    , check "кавычка, слэш и '=' в имени"
        (Right (Person "a\"b\\c = d" 1 2.5))
        (parseFields (renderFields (Person "a\"b\\c = d" 1 2.5)))
    , check "обычное экранирование Haskell в имени" (Right (Person "В" 1 1))
        (parseFields "name = \"\\1042\"\nage = 1\nweight = 1")
    -- часть 2: ошибки
    , check "ошибка: нет поля"
        True (isLeft (parseFields "name = \"x\"\nage = 1"))
    , check "ошибка: повтор поля"
        True (isLeft (parseFields "name = \"x\"\nage = 1\nage = 2\nweight = 1"))
    , check "ошибка: неизвестное поле"
        True (isLeft (parseFields "name = \"x\"\nage = 1\nweight = 1\nheight = 3"))
    , check "ошибка: возраст не целый"
        True (isLeft (parseFields "name = \"x\"\nage = 7.5\nweight = 1"))
    , check "ошибка: вес не число"
        True (isLeft (parseFields "name = \"x\"\nage = 7\nweight = много"))
    , check "ошибка: имя без кавычек"
        True (isLeft (parseFields "name = Винни\nage = 7\nweight = 1"))
    , check "ошибка: строка без '='"
        True (isLeft (parseFields "name \"x\"\nage = 7\nweight = 1"))
    , check "ошибка: пустой файл" True (isLeft (parseFields ""))
    ]
  files <- testFiles
  unless (and (results ++ files)) exitFailure
