cantor :: [(Integer, Integer)]
cantor = [ (i, s - i) | s <- [2..], i <- [1..s-1] ]
