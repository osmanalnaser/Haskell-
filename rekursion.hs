import Distribution.Simple.Utils (xargs)
length' :: [a] -> Integer
length' []     = 0 
length' (x:xs) = 1 + length' xs

--endrekursiv 
length'' :: [a] -> Integer
length''  list = len list 0 
    where 
        len [] acc = acc
        len (x:xs) acc = len xs(1 + acc)

reverse' :: [Integer] -> [Integer] 
reverse' [] = [] 
reverse' [x] = [x]
reverse' (x:xs) = reverse' xs ++ [x] 

--endrekursiv 
reverse'' :: [Integer] -> [Integer]
reverse'' list = rev list [] 
        where 
            rev [] acc = acc
            rev (x:xs) acc = rev xs (x:acc)

append' :: [a] -> [a] -> [a] 
append' [] xs = xs
append' ys [] = ys 
append' (x:xs) ys = x : (append' xs ys) 

--endrekursiv 
append'' :: [a] -> [a] -> [a] 
append'' list1 list2 = app list1 [] 
        where 
            app [] acc = reverse acc ++ list2
            app (x:xs) acc = app xs (x:acc) 


take' :: Integer -> [Integer] -> [Integer] 
take' 0 xs = [] 
take' y (x:xs) = x : take' (y-1) xs 

--endrekursiv 
take'' :: Integer -> [Integer] -> [Integer] 
take'' y xs = tk y xs [] 
        where tk 0 _ acc = acc
              tk y (x:xs) acc = tk (y-1) xs (acc ++ [x]) 