module FileIO (readUtf8, writeUtf8) where

import System.IO

-- Файлы всегда в UTF-8, независимо от локали и ОС (важно под Windows).
-- Чтение: \r\n превращается в \n. Запись: только \n.
readUtf8 :: FilePath -> IO String
readUtf8 f = withFile f ReadMode $ \h -> do
  hSetEncoding h utf8
  hSetNewlineMode h universalNewlineMode
  hGetContents' h

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 f s = withFile f WriteMode $ \h -> do
  hSetEncoding h utf8
  hSetNewlineMode h noNewlineTranslation
  hPutStr h s
