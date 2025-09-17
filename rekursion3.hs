palindrom :: String -> Bool 
palindrom [] = True 
palindrom [x] = True 
palindrom (x:xs) | x /= last xs = False 
                 | otherwise = palindrom (init xs) 

sieve :: Integer -> [Integer]
sieve n = sieve' [2..n] 
    where sieve' :: [Integer] -> [Integer]
          sieve' [] = [] 
          sieve' (x:xs) = x : sieve' [y | y <- xs, y `mod` x /= 0] 

quicksort :: [Integer] -> [Integer] 
quicksort [] = [] 
quicksort (x:xs) = smallerSorted ++ [x] ++ biggerSorted 
            where  smallerSorted = quicksort [y| y <- xs, y < x]
                   biggerSorted  = quicksort [z| z <- xs, z > x] 

fak :: Integer -> Integer
fak 0 = 1
fak n = n * fak (n-1)