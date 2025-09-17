
double :: Integer -> Integer 
double x = 2*x

vierfach :: Integer -> Integer 
vierfach x = 4*x

alleGleich :: Integer -> Integer -> Integer -> Bool 
alleGleich a b c = a == b && b == c 

ungerade :: Integer -> Bool 
ungerade x = (x `mod` 2) == 1

ende :: String -> Char 
ende xs = xs !! (length xs -1)
-- ende xs = last xs 

rest :: String -> String 
rest (x:xs) = xs 
--rest xs = tail xs 