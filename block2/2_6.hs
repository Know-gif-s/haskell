import Data.List (tails)

minDistance :: [(Double, Double)] -> Double
minDistance ps
  | null pairs = error "нужно хотя бы две точки"
  | otherwise  = sqrt (minimum [ dist2 p q | (p, q) <- pairs ])
  where
    pairs = [ (p, q) | (p : qs) <- tails ps, q <- qs ]
    dist2 (x1, y1) (x2, y2) = (x1 - x2) ^ 2 + (y1 - y2) ^ 2
