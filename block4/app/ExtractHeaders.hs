import qualified Data.ByteString.Char8 as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Texts (extractHeaders)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inp, out] -> B.readFile inp >>= B.writeFile out . B.unlines . extractHeaders
    _ -> hPutStrLn stderr "Использование: extract-headers ВХОД.html ВЫХОД" >> exitFailure
