import qualified Data.ByteString.Char8 as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Texts (countLt)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [f] -> B.readFile f >>= print . countLt
    _   -> hPutStrLn stderr "Использование: count-lt ВХОД.html" >> exitFailure
