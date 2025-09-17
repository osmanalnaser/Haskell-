import System.Posix (accessModes)
length' :: [a] -> Integer 
length' []     = 0 
length' (x:xs) = 1 + length' xs 

--endrekursiv 
length'' :: [a] -> Integer
length'' xs = len xs 0
    where     len [] acc = acc
              len (x:xs) acc = len xs (acc +1) 

reverse' :: [a] -> [a]
reverse' []     = [] 
reverse' [x]    = [x]
reverse' (x:xs) = reverse' xs ++ [x] 

--endrekursiv
reverse'' :: [a] -> [a] 
reverse'' xs = rev xs [] 
       where   rev [] acc     = acc
               rev (x:xs) acc = rev xs ([x] ++ acc)
 

append' :: [a] -> [a] -> [a] 
append' [] xs = xs
append' ys [] = ys
append' (x:xs) ys = [x] ++ (append' xs ys) 

--endrekursiv 
append'' :: [a] -> [a] -> [a] 
append'' list1 list2 = app list1 [] 
        where app [] acc = reverse acc ++ list2
              app (x:xs)  acc = app xs (x:acc) 

take' :: Integer -> [a] -> [a] 
take' 0 _ = [] 
take' y (x:xs) = [x] ++ take' (y-1) xs 

--endrekursiv 
take'' :: Integer -> [a] -> [a] 
take'' y xs = tk y xs [] 
    where tk 0 _ acc      = reverse acc 
          tk y (x:xs) acc = tk (y-1) xs (x:acc) 

maximum' :: Ord a => [a] -> a 
maximum' [x]    = x
maximum' (x:xs) | x > (head xs) = x 
                | otherwise   = maximum' xs 

--endrekursiv 
maximum'':: Ord a => [a] -> a 
maximum''(x:xs) = ma xs x
        where ma [] acc = acc 
              ma (y:ys) acc | y < acc = ma ys acc
                            | otherwise = ma ys y 






