import qualified Data.ByteString.Char8 as B
import Text.Regex.PCRE

main :: IO ()
main = do
  content <- B.readFile "L1.html"

  -- Задача 1: считаем символы '<'
  putStrLn ("Символов '<': " ++ show (B.count '<' content))

  -- Задача 2: каждая третья строка, начиная с третьей
  let ls     = B.lines content
      thirds = [ l | (i, l) <- zip [1 :: Int ..] ls, i `mod` 3 == 0 ]
  B.writeFile "third_lines.txt" (B.unlines thirds)

  -- Задача 3: URL из <a href="https://...">
  let linkRe  = "<a\\s+href=\"(https://[^\"]*)\""
      links   = content =~ linkRe :: [[B.ByteString]]
      urls    = map (!! 1) links
  B.writeFile "urls.txt" (B.unlines urls)

  -- Задача 4: заголовки <h1>..<h6>
  let hRe      = "(?i)<h([1-6])[^>]*>.*?</h\\1>"
      headers  = content =~ hRe :: [[B.ByteString]]
      titles   = map head headers
  B.writeFile "headers.txt" (B.unlines titles)
