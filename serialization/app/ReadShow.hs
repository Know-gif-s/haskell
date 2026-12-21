import FileIO (readUtf8)
import Person (Person, p1)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

-- Часть 1, пункт 4: прочитать p2 из файла методом read.
-- readMaybe использует тот же класс Read, что и read, но при неверном
-- файле даёт Nothing вместо аварийного завершения.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [f] -> do
      txt <- readUtf8 f
      case readMaybe txt :: Maybe Person of
        Just p2 -> do
          print p2
          putStrLn ("совпадает с p1: " ++ show (p2 == p1))
        Nothing -> hPutStrLn stderr "Файл не удалось прочитать как Person" >> exitFailure
    _ -> hPutStrLn stderr "Использование: read-show ФАЙЛ" >> exitFailure
