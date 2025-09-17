length' :: String -> Integer
length' xs = sum[1| _ <- xs] 

vokale :: String -> String 
vokale xs = [x| x <- xs, x `elem` "aAoOeEiI"]

faktoren :: Integer -> [Integer]
faktoren x = [y| y <- [1..x], (x `mod` y) == 0] 

div8Rest4 :: Integer -> Integer -> [Integer]
div8Rest4 a b = [x| x <- [a..b], (x `mod` 8) == 4]

geradeZahlen2 :: [Integer] -> [Integer]
geradeZahlen2 xs = [if even x then x else 2*x | x <- xs] 

pytri :: Integer -> [(Integer, Integer, Integer)]
pytri n = [(a, b, c) |a <- [1..n], b <- [1..a], c <- [1..b], a ^ 2 == (b ^ 2 + c ^2)]

