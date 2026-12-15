module Main where

import Data.List (find)

guarded :: Bool -> Double -> Maybe Double
guarded ok v=if ok then Just v else Nothing

f151 :: Double -> Maybe Double
f151 x=guarded (x /= -1) (x^2/(1 + x))

f152 :: Double -> Maybe Double
f152 x=guarded (3*x-x^3 >= 0) (sqrt (3*x-x^3))

f154a :: Double -> Maybe Double
f154a x=guarded (x^2-4 > 0) (logBase 10 (x^2-4))

f165 :: Double -> Maybe Double
f165 x =
  guarded
    (x >= 0 && x <= 2*pi && sin (2*x) >= 0 && sin (3*x) >= 0)
    (sqrt (sin (2*x))-sqrt (sin (3*x)))

f167 :: Double -> Maybe Double
f167 x=guarded (1-2*cos x > 0) (logBase 10 (1-2*cos x))

table :: String -> (Double -> Maybe Double) -> [Double] -> IO ()
table title f xs=do
  putStrLn title
  mapM_ row xs
  where
    row x=putStrLn ("  " ++ show x ++ " -> " ++ maybe "n/a" show (f x))

f411c :: Integer -> Double
f411c n=(x^2-1)/(2*x^2-x-1)
  where
    x=fromIntegral n

f431 :: Integer -> Double
f431 n=fromIntegral odds/fromIntegral evens
  where
    odds=sum [(2*k-1)^2 | k <- [1 .. n]]
    evens=sum [(2*k)^2 | k <- [1 .. n]]

f433 :: Integer -> Double
f433 n=fromIntegral cubes/fromIntegral (total^2)
  where
    terms=[3*k-2 | k <- [1 .. n]]
    cubes=sum (map (^ 3) terms)
    total=sum terms

fx :: Double -> Double
fx x=(x^2-1)/(2*x^2-x-1)

manualSeq :: String -> (Integer -> Double) -> IO ()
manualSeq title a=do
  putStrLn title
  mapM_ row (take 5 (iterate (* 10) 10))
  where
    row n=putStrLn ("  n=" ++ show n ++ ": " ++ show (a n))

manualAt :: String -> Double -> IO ()
manualAt title point=do
  putStrLn title
  mapM_ row (take 6 (iterate (/ 10) 0.1))
  where
    row h =
      putStrLn
        ( "  x=" ++ show (point-h) ++ ": " ++ show (fx (point-h))
            ++ "  |  x=" ++ show (point + h) ++ ": " ++ show (fx (point + h))
        )

withinEps :: Double -> Double -> [(a, Double)] -> Maybe (a, Double)
withinEps eps limit=find (\(_, v) -> abs (v-limit) < eps)

limit411c :: Double -> Maybe (Integer, Double)
limit411c eps=withinEps eps 0.5 [(n, f411c n) | n <- [2 ..]]

limit411b :: Double -> Maybe (Double, Double)
limit411b eps =
  withinEps eps (2/3) [(x, fx x) | k <- [1 :: Int ..], let x=1 + 0.5^k]

autoLimit :: Double -> (Integer -> Double) -> (Integer, Double)
autoLimit eps a=go 2
  where
    go n
      | abs (a (2*n)-a n) < eps=(2*n, a (2*n))
      | otherwise=go (2*n)

main :: IO ()
main=do
  putStrLn "=== Task 1 ==="
  table "151" f151 [-2, -1, 0, 1, 2]
  table "152" f152 [-2, -1.5,-1,-0.5, 0, 0.5, 1, 1.5, 2]
  table "154a" f154a [-3, -2.5, 0, 2.5, 3]
  table "165.3" f165 [fromIntegral k*pi/6 | k <- [0 .. 12 :: Int]]
  table "167" f167 [0, 1, 2, 3]

  putStrLn "=== Task 2 ==="
  manualSeq "411c, n -> inf" f411c
  manualSeq "431, n -> inf" f431
  manualSeq "433, n -> inf" f433
  manualAt "411a, x -> 0" 0
  manualAt "411b, x -> 1" 1

  putStrLn "=== Task 3 ==="
  print (limit411c 1e-6)
  print (limit411b 1e-6)

  putStrLn "=== Task 4 ==="
  print (autoLimit 1e-6 f411c)
