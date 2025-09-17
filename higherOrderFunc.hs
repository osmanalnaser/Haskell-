length' :: [a] -> Int 
length' = foldl (\x _ -> x + 1) 0  
--        foldr (\_ x -> x + 1) 0

any' :: (a -> Bool) -> [a] -> Bool 
any' f = foldl (\acc x -> acc || f x) False 
--       foldr ((||) . f) False 

maximum' :: (Ord a) => [a] -> a 
maximum' (x:xs) = foldl (\acc y -> if y > acc then y else acc) x xs 
--                foldr (\y acc -> if y > acc then y else acc) x xs 

unzip' :: [(a, b)] -> ([a], [b]) 
unzip' = foldl (\(xs, ys) (x, y) -> (xs ++ [x], ys ++ [y])) ([], [])

elem' :: (Eq a) => a -> [a] -> Bool 
elem' x = foldl(\acc y -> x == y || acc ) False 

all' :: (a -> Bool) -> [a] -> Bool 
all' f = foldl (\acc x -> f x ) False 

reverse' :: [a] -> [a] 
reverse' = foldl (\acc x -> x : acc) [] 

takeWhile' :: (a -> Bool) -> [a] -> [a] 
takeWhile' f = foldr (\x acc -> if f x then x : acc else []) [] 
-- takeWhile' f = foldr (\acc x-> if f x then x : acc else []) [] 


