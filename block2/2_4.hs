perfect :: [Integer]
perfect = [n | n <- [1..],sum [d | d <- [1..n `div` 2], n `mod` d == 0] == n]
