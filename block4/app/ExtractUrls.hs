import qualified Data.ByteString.Char8 as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Texts (extractUrls)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inp, out] -> B.readFile inp >>= B.writeFile out . B.unlines . extractUrls
    _ -> hPutStrLn stderr "Использование: extract-urls ВХОД.html ВЫХОД" >> exitFailure
