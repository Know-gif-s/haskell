import qualified Data.ByteString.Char8 as B
import Text.Regex.PCRE
import System.IO
import GHC.IO.Encoding (mkTextEncoding)

main :: IO ()
main = do
  content <- B.readFile "L1.html"

  -- Задача 1
  putStrLn ("Символов '<': " ++ show (B.count '<' content))

  -- Задача 2
  let ls     = B.lines content
      thirds = [ l | (i, l) <- zip [1 :: Int ..] ls, i `mod` 3 == 0 ]
  B.writeFile "third_lines.txt" (B.unlines thirds)

  -- Задача 3
  let linkRe = "<a\\s+href=\"(https://[^\"]*)\""
      links  = content =~ linkRe :: [[B.ByteString]]
      urls   = map (!! 1) links
  B.writeFile "urls.txt" (B.unlines urls)

  -- Задача 4
  let hRe     = "(?i)<h([1-6])[^>]*>.*?</h\\1>"
      headers = content =~ hRe :: [[B.ByteString]]
      titles  = map (!! 0) headers
  B.writeFile "headers.txt" (B.unlines titles)

  -- Задача 5
  saveCP866

saveCP866 :: IO ()
saveCP866 = do
  txt <- withFile "headers.txt" ReadMode $ \h -> do
    hSetEncoding h utf8
    hGetContents' h
  cp866 <- mkTextEncoding "CP866"
  withFile "headers_cp866.txt" WriteMode $ \h -> do
    hSetEncoding h cp866
    hPutStr h txt
