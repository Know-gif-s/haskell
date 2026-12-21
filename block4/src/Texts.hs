module Texts
  ( countLt, everyThird, extractUrls, extractHeaders
  , normalizeSpaces, recodeFile
  ) where

import qualified Data.ByteString.Char8 as B
import System.IO
import Text.Regex.PCRE

matchesOf :: String -> B.ByteString -> [[B.ByteString]]
matchesOf re txt = txt =~ re

-- 1. число символов '<'
countLt :: B.ByteString -> Int
countLt = B.count '<'

-- 2. каждый третий элемент, начиная с третьего
everyThird :: [a] -> [a]
everyThird (_ : _ : x : rest) = x : everyThird rest
everyThird _                  = []

-- 3. URL из <a ... href="https://..." ...>
urlRe :: String
urlRe = "(?i)<a\\s[^>]*?(?<![\\w-])href\\s*=\\s*([\"'])(https://[^\"']*)\\1"

extractUrls :: B.ByteString -> [B.ByteString]
extractUrls txt = [ url | [_, _, url] <- matchesOf urlRe txt ]

-- 4. заголовки <h1>..<h6>, в том числе многострочные
headerRe :: String
headerRe = "(?is)<h([1-6])\\b[^>]*>(?:(?!<h[1-6]\\b).)*?</h\\1\\s*>"

extractHeaders :: B.ByteString -> [B.ByteString]
extractHeaders txt = [ normalizeSpaces whole | (whole : _) <- matchesOf headerRe txt ]

-- любые ASCII-пробельные символы (включая переводы строк) -> один пробел.
-- Свой список вместо B.words: тот считал бы пробелом байт 0xA0,
-- входящий в UTF-8 код некоторых русских букв (например, «Р»).
normalizeSpaces :: B.ByteString -> B.ByteString
normalizeSpaces =
  B.intercalate (B.singleton ' ') . filter (not . B.null) . B.splitWith isAsciiSpace
  where isAsciiSpace c = c `elem` " \t\r\n\f\v"

-- 5, 6*. перекодировка текстового файла
recodeFile :: TextEncoding -> TextEncoding -> FilePath -> FilePath -> IO ()
recodeFile from to inp out = do
  txt <- withFile inp ReadMode $ \h -> do
    hSetEncoding h from
    hSetNewlineMode h noNewlineTranslation
    hGetContents' h
  withFile out WriteMode $ \h -> do
    hSetEncoding h to
    hSetNewlineMode h noNewlineTranslation
    hPutStr h txt
