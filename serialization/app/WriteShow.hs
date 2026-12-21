import FileIO (writeUtf8)
import Person (p1)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- Часть 1, пункт 3: записать p1 в файл методом show
main :: IO ()
main = do
  args <- getArgs
  case args of
    [f] -> writeUtf8 f (show p1 ++ "\n")
    _   -> hPutStrLn stderr "Использование: write-show ФАЙЛ" >> exitFailure
