import Data.Void (vacuous)
import Data.Time (TimeLocale(time12Fmt))
data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving Show 

leaf :: a -> BinTree a 
leaf x = Node x Empty Empty 

tree = Node 6 
           (Node 1 Empty (Node 3 Empty (leaf 5)))
           (Node 8 Empty (Node 12 (leaf 9) Empty))

balancedTree = Node 6
                   (Node 3 (leaf 1) (leaf 5))
                   (Node 9 (leaf 8) (leaf 12))

leaves :: Num a => BinTree b -> a 
leaves Empty = 0
leaves (Node _ Empty Empty) = 1
leaves (Node _ l r) = leaves l + leaves r 

search :: Ord a => a -> BinTree a -> Bool 
search  e Empty                    = False
search  e (Node v l r) | e < v     = search e l 
                       | e > v     = search e r
                       | otherwise = True 

expand :: Ord a => a -> BinTree a -> BinTree a 
expand e Empty                    = Node e Empty Empty
expand e (Node v l r) | e < v     = Node v (expand e l) r 
                      | e > v     = Node v l (expand e r)
                      | otherwise = Node v l r

findMin :: Ord a => BinTree a -> Maybe a 
findMin Empty                = Nothing 
findMin (Node x Empty Empty) = Just x 
findMin (Node _ l _)         = findMin l 

findMax :: Ord a => BinTree a -> Maybe a 
findMax Empty            = Nothing
findMax (Node v _ Empty) = Just v 
findMax (Node _ _ r)     = findMax r 

instance Foldable BinTree where 
    foldMap :: Monoid m => (a -> m) -> BinTree a -> m
    foldMap f Empty            = mempty 
    foldMap f (Node v l r) = f v <> foldMap f l <> foldMap f r


isBST :: Ord a => BinTree a -> Bool 
isBST (Node v l Empty) = isBST l && v > maximum l 
isBST (Node v Empty r) = isBST r && v < minimum r 
isBST (Node v l r)     = isBST l && isBST r && v > maximum l && v < minimum r 
isBST _                = True 

data UnOp  = Negate deriving Show 
data BinOp = Plus | Minus | Times | Division deriving Show
data Term a = C a | BinTerm BinOp (Term a) (Term a) | UnTerm UnOp (Term a) deriving Show 

eval :: Integral a => Term a -> a
eval (C v) = v
eval (BinTerm Plus t1 t2)    = eval t1 + eval t2
eval (BinTerm Minus t1 t2)   = eval t1 - eval t2
eval (BinTerm Times t1 t2)   = eval t1 * eval t2 
eval (BinTerm Division t1 t2)= eval t1 `div` eval t2 
eval (UnTerm Negate t)       = - (eval t)

simplify :: Term a -> Term a
simplify (UnTerm Negate (UnTerm Negate t)) = simplify t
simplify (BinTerm Plus t1 (UnTerm Negate t2)) = simplify $ BinTerm Minus t1 t2
simplify (BinTerm Minus t1 (UnTerm Negate t2)) = simplify $ BinTerm Plus t1 t2
simplify (BinTerm op t1 t2) = BinTerm op (simplify t1) (simplify t2) 
simplify (UnTerm op t) = UnTerm op (simplify t) 
simplify (C v) = C v
  
