import FileIO (writeUtf8)
import Person (p1, renderFields)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Часть 2: записать p1 в формате «поле = значение», три строки
main :: IO ()
main = do
  args <- getArgs
  case args of
    [f] -> writeUtf8 f (renderFields p1)
    _   -> hPutStrLn stderr "Использование: write-fields ФАЙЛ" >> exitFailure
