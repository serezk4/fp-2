module AvlDict (Dict, empty, fromList, insert, delete, lookup, filter, map, foldl, foldr, toList) where

import Data.Validity (Validity (..), annotate, check)
import Prelude hiding (filter, foldl, foldr, lookup, map)
import qualified Prelude as P

data Dict k v
  = Empty
  | Node
      { nodeHeight :: Int,
        left :: Dict k v,
        key :: k,
        value :: v,
        right :: Dict k v
      }

empty :: Dict k v
empty = Empty

height :: Dict k v -> Int
height Empty = 0
height Node {nodeHeight = h} = h

node :: Dict k v -> k -> v -> Dict k v -> Dict k v
node l k v r = Node (1 + max (height l) (height r)) l k v r

rotateRight :: Dict k v -> Dict k v
rotateRight (Node _ (Node _ ll lk lv lr) k v r) = node ll lk lv (node lr k v r)
rotateRight t = t

rotateLeft :: Dict k v -> Dict k v
rotateLeft (Node _ l k v (Node _ rl rk rv rr)) = node (node l k v rl) rk rv rr
rotateLeft t = t

balance :: Dict k v -> k -> v -> Dict k v -> Dict k v
balance l k v r
  | height l - height r > 1 =
      case l of
        Node _ ll _ _ lr | height ll < height lr -> rotateRight (node (rotateLeft l) k v r)
        _ -> rotateRight (node l k v r)
  | height r - height l > 1 =
      case r of
        Node _ rl _ _ rr | height rr < height rl -> rotateLeft (node l k v (rotateRight r))
        _ -> rotateLeft (node l k v r)
  | otherwise = node l k v r

insert :: (Ord k) => k -> v -> Dict k v -> Dict k v
insert k v Empty = node Empty k v Empty
insert k v (Node _ l oldKey oldValue r) =
  case compare k oldKey of
    LT -> balance (insert k v l) oldKey oldValue r
    GT -> balance l oldKey oldValue (insert k v r)
    EQ -> node l k v r

lookup :: (Ord k) => k -> Dict k v -> Maybe v
lookup _ Empty = Nothing
lookup k (Node _ l oldKey v r) =
  case compare k oldKey of
    LT -> lookup k l
    GT -> lookup k r
    EQ -> Just v

delete :: (Ord k) => k -> Dict k v -> Dict k v
delete _ Empty = Empty
delete k (Node _ l oldKey v r) =
  case compare k oldKey of
    LT -> balance (delete k l) oldKey v r
    GT -> balance l oldKey v (delete k r)
    EQ -> case r of
      Empty -> l
      _ ->
        let (minKey, minValue, rest) = removeMin r
         in balance l minKey minValue rest

removeMin :: Dict k v -> (k, v, Dict k v)
removeMin (Node _ Empty k v r) = (k, v, r)
removeMin (Node _ l k v r) =
  let (minKey, minValue, rest) = removeMin l
   in (minKey, minValue, balance rest k v r)
removeMin Empty = error "removeMin: empty tree"

fromList :: (Ord k) => [(k, v)] -> Dict k v
fromList = P.foldl (\d (k, v) -> insert k v d) empty

filter :: (Ord k) => (v -> Bool) -> Dict k v -> Dict k v
filter p d = collect d empty
  where
    collect Empty acc = acc
    collect (Node _ l k v r) acc
      | p v = insert k v rest
      | otherwise = rest
      where
        rest = collect l (collect r acc)

map :: (a -> b) -> Dict k a -> Dict k b
map _ Empty = Empty
map f (Node h l k v r) = Node h (map f l) k (f v) (map f r)

foldr :: (v -> b -> b) -> b -> Dict k v -> b
foldr _ acc Empty = acc
foldr f acc (Node _ l _ v r) = foldr f (f v (foldr f acc r)) l

foldl :: (b -> v -> b) -> b -> Dict k v -> b
foldl _ acc Empty = acc
foldl f acc (Node _ l _ v r) = foldl f (f (foldl f acc l) v) r

toList :: Dict k v -> [(k, v)]
toList d = collect d []
  where
    collect Empty acc = acc
    collect (Node _ l k v r) acc = collect l ((k, v) : collect r acc)

instance (Ord k) => Semigroup (Dict k v) where
  Empty <> b = b
  Node _ l k v r <> b = insert k v (l <> (r <> b))

instance (Ord k) => Monoid (Dict k v) where
  mempty = empty

pushLeft :: Dict k v -> [Dict k v] -> [Dict k v]
pushLeft Empty stack = stack
pushLeft t stack = pushLeft (left t) (t : stack)

instance (Eq k, Eq v) => Eq (Dict k v) where
  a == b = equal (pushLeft a []) (pushLeft b [])
    where
      equal [] [] = True
      equal (x : xs) (y : ys) =
        key x == key y
          && value x == value y
          && equal (pushLeft (right x) xs) (pushLeft (right y) ys)
      equal _ _ = False

instance (Show k, Show v) => Show (Dict k v) where
  show d = "fromList " ++ show (toList d)

instance Functor (Dict k) where
  fmap = map

instance Foldable (Dict k) where
  foldr = foldr
  foldl = foldl

instance (Ord k, Validity k, Validity v) => Validity (Dict k v) where
  validate = checkTree Nothing Nothing
    where
      checkTree _ _ Empty = mempty
      checkTree lo hi (Node h l k v r) =
        mconcat
          [ check (maybe True (< k) lo && maybe True (> k) hi) "Keys are ordered",
            check (abs (height l - height r) <= 1) "Subtree heights differ by at most one",
            check (h == 1 + max (height l) (height r)) "Stored height is correct",
            annotate k "Key",
            annotate v "Value",
            checkTree lo (Just k) l,
            checkTree (Just k) hi r
          ]
