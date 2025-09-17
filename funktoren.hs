import Data.Time.Format.ISO8601 (yearFormat)
import Text.XHtml (base)
data Triple a = Triple a a a deriving Eq 

instance (Show a) => Show (Triple a) where 
    show (Triple x y z) = "<" ++ show x ++ ", " ++ show y ++ ", " ++ show z ++ ">" 

tfst :: Triple a -> a
tsnd :: Triple a -> a
ttrd :: Triple a -> a
tfst (Triple x _ _) = x 
tsnd (Triple _ y _) = y
ttrd (Triple _ _ z) = z 

x :: Num a => Triple a -> Triple a -> Triple a 
x (Triple a b c) (Triple d e f) = Triple (b * f - c * e) (c * d - a * f) (a * c - b * d)

instance Functor Triple where 
    fmap f (Triple x y z) = Triple (f x) (f y) (f z)

scalarMult :: Num a => a -> Triple a -> Triple a 
scalarMult s v = fmap (* s) v
-- scalarMult = fmap . (*) 

