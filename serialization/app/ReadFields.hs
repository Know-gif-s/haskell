import FileIO (readUtf8)
import Person (parseFields)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Часть 2: прочитать Person из файла «поле = значение» (порядок любой)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [f] -> do
      txt <- readUtf8 f
      case parseFields txt of
        Right p  -> print p
        Left err -> hPutStrLn stderr ("Ошибка: " ++ err) >> exitFailure
    _ -> hPutStrLn stderr "Использование: read-fields ФАЙЛ" >> exitFailure
