import qualified Data.IntSet as S
import Data.List (foldl')

f1 :: [Int] -> Int
f1 xs = go 0
  where
    present = S.fromList xs
    go n
      | S.member n present = go (n + 1)
      | otherwise          = n


f2 :: Ord a => [a] -> [a] -> [a]
f2 [] ys  = ys
f2 xs [] = xs
f2 l1@(x:xs) l2@(y:ys)
    | x <= y    = x : f2 xs l2
    | otherwise = y : f2 l1 ys

count :: Eq a => a -> [a] -> Int
count e = foldl' step 0
    where
    step acc x
        | x == e    = acc + 1
        | otherwise = acc


majority  :: Eq a => [a] -> Maybe a
majority xs = case [ x | x <- xs, 2 * count x xs > length xs ] of
    (x : _) -> Just x
    []      -> Nothing

--Бойер-Мур ???
majority2 :: Eq a => [a] -> Maybe a
majority2 xs =
    case fst (foldl' vote (Nothing, 0 :: Int) xs) of
    Nothing -> Nothing
    Just c
        | 2 * count c xs > length xs -> Just c
        | otherwise                  -> Nothing
    where
        vote (Nothing, _) x = (Just x, 1)
        vote (Just c, k) x
            | k == 0    = (Just x, 1)
            | x == c    = (Just c, k + 1)
            | otherwise = (Just c, k - 1)
