import Control.Monad (when)
-- foo x = x * 4
-- foo = (*4)

-- foo2 x = succ (succ x)
-- foo2 = succ . succ 
 

-- foo3 x y = (y, x)
-- foo3 =  flip (,) 

-- foo4 x = x `mod` 2 == 1
-- foo4 = (1==) . (`mod` 2)
 
-- foo5 x = sqrt ( 5 *(sum(take x[1..5])))
-- foo5 = sqrt . (5*) . sum .flip take[1..5] 

-- foo6 (x:_) = "River" ++ [x] ++ "Plate"
-- foo6 = ("River" ++) . (: "Plate") . head


sumUngeradeQuad = sum (takeWhile (<10000) (filter odd (map (^2) [1..]))) 




laenge :: (Integral a) => a -> Int
laenge n = length [ x | x <- [1..n], length (chain x) >= 15] 

    where chain :: (Integral a) => a -> [a] 
          chain 1 = [1] 
          chain n | even n = n : chain ( n `div` 2)
                  | odd  n = n : chain (n * 3 + 1)

laenge' :: Int
laenge' = length (filter (\xs -> length xs > 15) (map chain [1..100]))
    where chain :: (Integral a) => a -> [a] 
          chain 1 = [1] 
          chain n | even n = n : chain ( n `div` 2)
                  | odd  n = n : chain (n * 3 + 1)