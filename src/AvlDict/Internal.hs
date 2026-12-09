module AvlDict.Internal
  ( Tree (..),
    height,
    size,
    node,
    balance,
    link,
    merge,
    split,
    lookup,
    insertWith,
    delete,
    filterWithKey,
    mapWithKey,
    foldrWithKey,
    foldlWithKey,
    traverseWithKey,
    unionWith,
    Cursor,
    cursor,
    next,
    valid,
  )
where

import Prelude hiding (lookup)

data Tree k v
  = Leaf
  | Node !Int !Int !(Tree k v) !k v !(Tree k v)

height :: Tree k v -> Int
height Leaf = 0
height (Node h _ _ _ _ _) = h

size :: Tree k v -> Int
size Leaf = 0
size (Node _ s _ _ _ _) = s

node :: Tree k v -> k -> v -> Tree k v -> Tree k v
node l k v r = Node (1 + max (height l) (height r)) (size l + size r + 1) l k v r

skew :: Tree k v -> Int
skew Leaf = 0
skew (Node _ _ l _ _ r) = height l - height r

rotateR :: Tree k v -> Tree k v
rotateR (Node _ _ (Node _ _ ll lk lv lr) k v r) = node ll lk lv (node lr k v r)
rotateR t = t

rotateL :: Tree k v -> Tree k v
rotateL (Node _ _ l k v (Node _ _ rl rk rv rr)) = node (node l k v rl) rk rv rr
rotateL t = t

balance :: Tree k v -> k -> v -> Tree k v -> Tree k v
balance l k v r
  | d > 1 = rotateR (node (if skew l < 0 then rotateL l else l) k v r)
  | d < -1 = rotateL (node l k v (if skew r > 0 then rotateR r else r))
  | otherwise = node l k v r
  where
    d = height l - height r

link :: Tree k v -> k -> v -> Tree k v -> Tree k v
link (Node hl _ ll lk lv lr) k v r
  | hl > height r + 1 = balance ll lk lv (link lr k v r)
link l k v (Node hr _ rl rk rv rr)
  | hr > height l + 1 = balance (link l k v rl) rk rv rr
link l k v r = node l k v r

minView :: Tree k v -> Maybe (k, v, Tree k v)
minView Leaf = Nothing
minView (Node _ _ Leaf k v r) = Just (k, v, r)
minView (Node _ _ l k v r) = fmap (\(mk, mv, l') -> (mk, mv, balance l' k v r)) (minView l)

merge :: Tree k v -> Tree k v -> Tree k v
merge l r = maybe l (\(k, v, r') -> link l k v r') (minView r)

split :: (Ord k) => k -> Tree k v -> (Tree k v, Maybe v, Tree k v)
split _ Leaf = (Leaf, Nothing, Leaf)
split k (Node _ _ l kx x r) = case compare k kx of
  LT -> let (ll, m, lr) = split k l in (ll, m, link lr kx x r)
  GT -> let (rl, m, rr) = split k r in (link l kx x rl, m, rr)
  EQ -> (l, Just x, r)

lookup :: (Ord k) => k -> Tree k v -> Maybe v
lookup _ Leaf = Nothing
lookup k (Node _ _ l kx x r) = case compare k kx of
  LT -> lookup k l
  GT -> lookup k r
  EQ -> Just x

insertWith :: (Ord k) => (v -> v -> v) -> k -> v -> Tree k v -> Tree k v
insertWith f k v = go
  where
    go Leaf = node Leaf k v Leaf
    go (Node h s l kx x r) = case compare k kx of
      LT -> balance (go l) kx x r
      GT -> balance l kx x (go r)
      EQ -> Node h s l k (f v x) r

delete :: (Ord k) => k -> Tree k v -> Tree k v
delete k = go
  where
    go Leaf = Leaf
    go (Node _ _ l kx x r) = case compare k kx of
      LT -> balance (go l) kx x r
      GT -> balance l kx x (go r)
      EQ -> merge l r

filterWithKey :: (k -> v -> Bool) -> Tree k v -> Tree k v
filterWithKey _ Leaf = Leaf
filterWithKey p (Node _ _ l k v r)
  | p k v = link l' k v r'
  | otherwise = merge l' r'
  where
    l' = filterWithKey p l
    r' = filterWithKey p r

mapWithKey :: (k -> a -> b) -> Tree k a -> Tree k b
mapWithKey _ Leaf = Leaf
mapWithKey f (Node h s l k v r) = Node h s (mapWithKey f l) k (f k v) (mapWithKey f r)

foldrWithKey :: (k -> v -> b -> b) -> b -> Tree k v -> b
foldrWithKey f = go
  where
    go acc Leaf = acc
    go acc (Node _ _ l k v r) = go (f k v (go acc r)) l

foldlWithKey :: (b -> k -> v -> b) -> b -> Tree k v -> b
foldlWithKey f = go
  where
    go acc Leaf = acc
    go acc (Node _ _ l k v r) = go (f (go acc l) k v) r

traverseWithKey :: (Applicative t) => (k -> a -> t b) -> Tree k a -> t (Tree k b)
traverseWithKey f = go
  where
    go Leaf = pure Leaf
    go (Node h s l k v r) = (\l' v' r' -> Node h s l' k v' r') <$> go l <*> f k v <*> go r

unionWith :: (Ord k) => (v -> v -> v) -> Tree k v -> Tree k v -> Tree k v
unionWith _ t Leaf = t
unionWith _ Leaf t = t
unionWith f (Node _ _ l1 k v1 r1) t2 =
  let (l2, m, r2) = split k t2
   in link (unionWith f l1 l2) k (maybe v1 (f v1) m) (unionWith f r1 r2)

data Cursor k v = Done | Step k v (Tree k v) (Cursor k v)

pushLeft :: Tree k v -> Cursor k v -> Cursor k v
pushLeft Leaf c = c
pushLeft (Node _ _ l k v r) c = pushLeft l (Step k v r c)

cursor :: Tree k v -> Cursor k v
cursor t = pushLeft t Done

next :: Cursor k v -> Maybe (k, v, Cursor k v)
next Done = Nothing
next (Step k v r c) = Just (k, v, pushLeft r c)

valid :: (Ord k) => Tree k v -> Bool
valid t = ordered Nothing Nothing t && balanced t
  where
    ordered _ _ Leaf = True
    ordered lo hi (Node _ _ l k _ r) =
      maybe True (< k) lo && maybe True (> k) hi && ordered lo (Just k) l && ordered (Just k) hi r
    balanced Leaf = True
    balanced n@(Node h s l _ _ r) =
      abs (skew n) <= 1
        && h == 1 + max (height l) (height r)
        && s == 1 + size l + size r
        && balanced l
        && balanced r
