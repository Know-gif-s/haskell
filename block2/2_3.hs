primPythTriples :: [(Integer, Integer, Integer)]
primPythTriples =
  [ (x, y, z) | z <- [1..], x <- [1..z], y <- [x..z]
              , x*x + y*y == z*z
              , gcd x y == 1 ]
