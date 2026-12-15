pythTriples :: [(Integer, Integer, Integer)]
pythTriples = [ (x, y, z) | z <- [1..], x <- [1..z], y <- [x..z], x*x + y*y == z*z ]
