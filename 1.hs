uncurry1 f = \(x,y) -> f x y

uncurry2 f (x,y) = f x y
add2 :: Int->Int->Int
add2 x y = x+y
main:: IO()
main=do
    print(uncurry2 add2 (3,4))
    print(uncurry1 add2 (3, 4))