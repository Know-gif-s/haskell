{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import           Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.Word (Word8)
import           GHC.IO.Encoding (mkTextEncoding)
import           System.Directory (getTemporaryDirectory, removeFile)
import           System.Exit (exitFailure)
import           System.IO (hClose, openTempFile, utf8)
import           Texts

-- байты UTF-8 из обычной строки (B.pack обрезал бы кириллицу)
u8 :: String -> B.ByteString
u8 = TE.encodeUtf8 . T.pack

check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check name expected actual
  | expected == actual = putStrLn ("ok   " ++ name) >> return True
  | otherwise = do
      putStrLn ("FAIL " ++ name)
      putStrLn ("  ожидалось: " ++ show expected)
      putStrLn ("  получено:  " ++ show actual)
      return False

urlInput :: B.ByteString
urlInput = B.unlines
  [ "<a href=\"https://a.ru/x\">1</a>"
  , "<a class=\"c\" id=\"i\" href=\"https://b.ru/y?q=1&amp;z\">2</a>"
  , "<A HREF=\"https://c.ru\">3</A>"
  , "<a\n   id='x'\n   href='https://d.ru/z'>4</a>"
  , "<a href=\"http://plain.ru\">нет</a>"
  , "<a data-href=\"https://e.ru\">нет</a>"
  , "<abbr href=\"https://f.ru\">нет</abbr>"
  ]

headerInput :: B.ByteString
headerInput = u8 $ concat
  [ "<h2>Введение</h2>\r\n"
  , "<p>текст</p>\r\n"
  , "<H3 id=\"x\">Заголовок</H3>\r\n"
  , "<h4>Первая\r\n   вторая</h4>\r\n"
  , "<h3>не закрыт\r\n"
  , "<h3>Настоящий</h3>\r\n"
  , "<h7>нет</h7>\r\n"
  , "<h5>a</h6>\r\n"
  ]

testRecode :: String -> String -> [Word8] -> IO Bool
testRecode label encName expected = do
  tmp <- getTemporaryDirectory
  (inp, h1) <- openTempFile tmp "in.txt"
  BS.hPut h1 (u8 "Привет\nмир\n") >> hClose h1
  (out, h2) <- openTempFile tmp "out.txt"
  hClose h2
  enc <- mkTextEncoding encName
  recodeFile utf8 enc inp out
  got <- BS.readFile out
  mapM_ removeFile [inp, out]
  check label (BS.pack expected) got

main :: IO ()
main = do
  results <- sequence
    [ check "countLt: пустой"  0 (countLt "")
    , check "countLt: три '<'" 3 (countLt "<a><b><c>")
    , check "everyThird [1..10]" [3, 6, 9 :: Int] (everyThird [1 .. 10])
    , check "everyThird: короткий"  ([] :: [Int]) (everyThird [1, 2])
    , check "everyThird: пустой"    ([] :: [Int]) (everyThird [])
    , check "everyThird: строки"
        ["c", "f" :: B.ByteString] (everyThird (B.lines "a\nb\nc\nd\ne\nf\ng"))
    , check "extractUrls: атрибуты до href, регистр, многострока, кавычки"
        [ "https://a.ru/x", "https://b.ru/y?q=1&amp;z"
        , "https://c.ru", "https://d.ru/z" ]
        (extractUrls urlInput)
    , check "extractUrls: пустой вход" [] (extractUrls "")
    , check "extractHeaders: регистр, многострочный, мусор"
        (map u8 [ "<h2>Введение</h2>"
                , "<H3 id=\"x\">Заголовок</H3>"
                , "<h4>Первая вторая</h4>"
                , "<h3>Настоящий</h3>" ])
        (extractHeaders headerInput)
    , check "normalizeSpaces не портит байт 0xA0 (буква «Р»)"
        (u8 "<h3>Работа</h3>") (normalizeSpaces (u8 "<h3>Работа</h3>"))
    , testRecode "CP866"  "CP866"
        [0x8F,0xE0,0xA8,0xA2,0xA5,0xE2,0x0A,0xAC,0xA8,0xE0,0x0A]
    ]
  unless (and results) exitFailure
