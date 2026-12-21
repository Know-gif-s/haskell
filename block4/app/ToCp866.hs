import GHC.IO.Encoding (mkTextEncoding)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr, utf8)
import Texts (recodeFile)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [inp, out] -> do
      cp866 <- mkTextEncoding "CP866"
      recodeFile utf8 cp866 inp out
    _ -> hPutStrLn stderr "Использование: to-cp866 ВХОД(UTF-8) ВЫХОД(CP866)" >> exitFailure
