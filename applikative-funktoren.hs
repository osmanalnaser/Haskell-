data Liste a = Nil | Cons a (Liste a) deriving Show 

instance Functor Liste where 
    fmap f Nil = Nil 
    fmap f (Cons x xs) = Cons (f x) (fmap f xs)



negateFunctor :: (Functor f, Num b) => f b -> f b 
negateFunctor xs = fmap negate xs 

instance Applicative Liste where 
    pure x = Cons x (pure x)
    Nil         <*> _           = Nil 
    _           <*> Nil         = Nil 
    (Cons f fs) <*> (Cons x xs) = Cons (f x) (fs <*> xs)

-- zipWith' f xs ys = fmap f xs <*> ys 
zipWith' f xs ys = f <$> xs <*> ys 


type Money   = Int 
type Account = (Money, Money)

withdraw :: Money -> Account -> Maybe Account 
withdraw n (debit, credit) | n < 0                    = Nothing 
                           | credit - (debit + n) < 0 = Nothing 
                           | otherwise                = Just (debit + n, credit)

deposit :: Money -> Account -> Maybe Account 
deposit n (debit, credit) | n < 0                     = Nothing 
                          | otherwise                 = Just (debit, credit + n)


bmDO :: Maybe Account 
bmDO = deposit (150 * 10 ^6) (0,0)
   >>= withdraw(100 * 10 ^6) 
   >>= withdraw( 40 * 10 ^6) 
   >>= withdraw( 15 * 10 ^6) 
   >>= deposit ( 39 * 10 ^6) 
    

bIDO :: Maybe Account 
bIDO = do 
    start <- return  (0, 0)
    op1   <- deposit ( 20 * 10 ^6) start 
    op2   <- withdraw( 15 * 10 ^6) op1 
    op3   <- deposit ( 30 * 10 ^6) op2
    op4   <- deposit ( 20 * 10 ^6) op3
    op5   <- deposit ( 10 * 10 ^6) op4
    return op5


type Balance = Money 

accountState :: Account -> Maybe Balance 
accountState (debit, credit) = Just (credit - debit) 

--Do Notation 
bmDOState :: Maybe Balance
bmDOState = do 
    account <- bmDO 
    accountState account 

bIDOState :: Maybe Balance 
bIDOState = do 
    account <- bIDO 
    accountState account 

bmOP :: Maybe Account
bmOP = Just (100, 200)

bIOP :: Maybe Account
bIOP = Just (50, 300)

-- >>= Notation 
bmOPState :: Maybe Balance 
bmOPState = bmOP >>= accountState 

bIOPState :: Maybe Balance 
bIOPState = bIOP >>= accountState 



data Box o = Empty String | Full o deriving Show 

instance Functor Box where 
    fmap :: (a -> b) -> Box a -> Box b 
    fmap f (Empty l) = Empty l 
    fmap f (Full o)  = Full (f o) 

instance Applicative Box where 
    pure :: o -> Box o 
    pure o = Full o 

    (<*>) :: Box (a -> b) -> Box a -> Box b 
    (<*>) (Empty l) _       = Empty l 
    (<*>) _ (Empty l)       = Empty l
    (<*>) (Full f) (Full o) = Full (f o)

instance Monad Box where 
    return :: r -> Box r 
    return = pure 

    (>>=) :: Box a -> (a -> Box b) -> Box b 
    (>>=) (Empty l) _ = Empty l 
    (>>=) (Full o) f  = f o 