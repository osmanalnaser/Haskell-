data ML a = E | L a (ML a) deriving Show 
-- E steht für leere Liste, L für die Liste mit mind einem Element 
myList :: ML Integer 
myList = L 1 (L 2 ( L 3 (L 4 E))) 

myHead :: ML a -> a 
myHead E = error "Empty List"
myHead (L x _) = x 

myAppend :: ML a -> ML a -> ML a 
myAppend E xs = xs 
myAppend ys E = ys 
myAppend (L x xs) ys = L x (myAppend xs ys) 

myAdd :: (Num a) => ML a -> ML a -> ML a 
myAdd E _ = E 
myAdd _ E = E
myAdd (L x xs) (L y ys) = L (x + y) (myAdd xs ys)

myString :: (Show a) => ML a -> String 
myString E        = "" 
myString (L x E)  = show x 
myString (L x xs) = show x ++ ", " ++ myString xs 

myLess  :: (Ord a) => ML a -> ML a -> Bool 
myLess E _ = True 
myLess _ E = False 
myLess (L x xs) (L y ys) | x < y     = True 
                         | x > y     = False 
                         | otherwise = myLess xs ys 
