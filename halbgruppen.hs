import Data.Semigroup 
import Data.Monoid 

test = [1, 2] <> [3, 4]

newtype ComplexNumber = C (Double, Double)

instance Semigroup ComplexNumber where 
    (<>) :: ComplexNumber -> ComplexNumber -> ComplexNumber 
    (C (r1, i1)) <> (C (r2, i2)) = C (r1 * r2 - i1 * i2, r1 * i2 + i1 * r2)

instance Monoid ComplexNumber where 
    mempty :: ComplexNumber 
    mempty = C (1, 0)

instance Show ComplexNumber where 
    show :: ComplexNumber -> String 
    show (C (r, i)) = show r ++ signChar ++ show (abs i) ++ "i"
        where signChar = if i < 0 then " - " else " + "

newtype RGB = RGB (Integer, Integer, Integer) deriving Show

instance Semigroup RGB where 
    (<>) :: RGB -> RGB -> RGB
    ( RGB (r1, g1, b1)) <> (RGB (r2, g2, b2)) = RGB (min (r1 + r2) 255,
                                                     min (g1 + g2) 255,
                                                     min (b1 + b2) 255)

instance Monoid RGB where 
    mempty = RGB (0, 0, 0) 
 






