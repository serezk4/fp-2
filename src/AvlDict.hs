module AvlDict
  ( Dict,
    empty,
    singleton,
    fromList,
    insert,
    insertWith,
    delete,
    adjust,
    lookup,
    findWithDefault,
    member,
    size,
    null,
    union,
    unionWith,
    filter,
    filterWithKey,
    map,
    mapWithKey,
    foldr,
    foldl,
    foldrWithKey,
    foldlWithKey,
    toList,
    keys,
    elems,
    valid,
  )
where

import qualified AvlDict.Internal as T
import qualified Data.Foldable as F
import Data.Maybe (fromMaybe, isJust)
import Prelude hiding (filter, foldl, foldr, lookup, map, null)
import qualified Prelude as P

newtype Dict k v = Dict (T.Tree k v)

empty :: Dict k v
empty = Dict T.Leaf

singleton :: k -> v -> Dict k v
singleton k v = Dict (T.node T.Leaf k v T.Leaf)

fromList :: (Ord k) => [(k, v)] -> Dict k v
fromList = P.foldl (\d (k, v) -> insert k v d) empty

insert :: (Ord k) => k -> v -> Dict k v -> Dict k v
insert = insertWith const

insertWith :: (Ord k) => (v -> v -> v) -> k -> v -> Dict k v -> Dict k v
insertWith f k v (Dict t) = Dict (T.insertWith f k v t)

delete :: (Ord k) => k -> Dict k v -> Dict k v
delete k (Dict t) = Dict (T.delete k t)

adjust :: (Ord k) => (v -> v) -> k -> Dict k v -> Dict k v
adjust f k d = maybe d (\v -> insert k (f v) d) (lookup k d)

lookup :: (Ord k) => k -> Dict k v -> Maybe v
lookup k (Dict t) = T.lookup k t

findWithDefault :: (Ord k) => v -> k -> Dict k v -> v
findWithDefault def k = fromMaybe def . lookup k

member :: (Ord k) => k -> Dict k v -> Bool
member k = isJust . lookup k

size :: Dict k v -> Int
size (Dict t) = T.size t

null :: Dict k v -> Bool
null d = size d == 0

union :: (Ord k) => Dict k v -> Dict k v -> Dict k v
union = unionWith const

unionWith :: (Ord k) => (v -> v -> v) -> Dict k v -> Dict k v -> Dict k v
unionWith f (Dict a) (Dict b) = Dict (T.unionWith f a b)

filter :: (v -> Bool) -> Dict k v -> Dict k v
filter p = filterWithKey (const p)

filterWithKey :: (k -> v -> Bool) -> Dict k v -> Dict k v
filterWithKey p (Dict t) = Dict (T.filterWithKey p t)

map :: (a -> b) -> Dict k a -> Dict k b
map f = mapWithKey (const f)

mapWithKey :: (k -> a -> b) -> Dict k a -> Dict k b
mapWithKey f (Dict t) = Dict (T.mapWithKey f t)

foldr :: (v -> b -> b) -> b -> Dict k v -> b
foldr f = foldrWithKey (const f)

foldl :: (b -> v -> b) -> b -> Dict k v -> b
foldl f = foldlWithKey (\acc _ v -> f acc v)

foldrWithKey :: (k -> v -> b -> b) -> b -> Dict k v -> b
foldrWithKey f z (Dict t) = T.foldrWithKey f z t

foldlWithKey :: (b -> k -> v -> b) -> b -> Dict k v -> b
foldlWithKey f z (Dict t) = T.foldlWithKey f z t

toList :: Dict k v -> [(k, v)]
toList = foldrWithKey (\k v acc -> (k, v) : acc) []

keys :: Dict k v -> [k]
keys = foldrWithKey (\k _ acc -> k : acc) []

elems :: Dict k v -> [v]
elems = foldr (:) []

valid :: (Ord k) => Dict k v -> Bool
valid (Dict t) = T.valid t

instance (Eq k, Eq v) => Eq (Dict k v) where
  Dict a == Dict b = T.size a == T.size b && go (T.cursor a) (T.cursor b)
    where
      go x y = case (T.next x, T.next y) of
        (Nothing, Nothing) -> True
        (Just (k1, v1, x'), Just (k2, v2, y')) -> k1 == k2 && v1 == v2 && go x' y'
        _ -> False

instance (Ord k, Ord v) => Ord (Dict k v) where
  compare (Dict a) (Dict b) = go (T.cursor a) (T.cursor b)
    where
      go x y = case (T.next x, T.next y) of
        (Nothing, Nothing) -> EQ
        (Nothing, Just _) -> LT
        (Just _, Nothing) -> GT
        (Just (k1, v1, x'), Just (k2, v2, y')) -> compare k1 k2 <> compare v1 v2 <> go x' y'

instance (Show k, Show v) => Show (Dict k v) where
  showsPrec p d = showParen (p > 10) (showString "fromList " . shows (toList d))

instance (Ord k) => Semigroup (Dict k v) where
  (<>) = union

instance (Ord k) => Monoid (Dict k v) where
  mempty = empty

instance Functor (Dict k) where
  fmap = map

instance Foldable (Dict k) where
  foldr = foldr
  foldl = foldl
  foldMap f = foldr (\v acc -> f v <> acc) mempty
  length = size
  null = null
  toList = elems

instance Traversable (Dict k) where
  traverse f (Dict t) = Dict <$> T.traverseWithKey (const f) t
