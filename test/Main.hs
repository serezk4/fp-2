{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import AvlDict (Dict)
import qualified AvlDict as D
import Data.Bifunctor (second)
import Data.GenValidity (GenValid (..))
import Data.Maybe (isNothing)
import Data.Validity (Validity (..), isValid)
import Test.Hspec
import Test.QuickCheck (oneof)
import Test.Validity (forAllValid)

data Value = Number Int | Text String
  deriving (Eq, Show)

instance Validity Value where
  validate (Number n) = validate n
  validate (Text s) = validate s

instance GenValid Value where
  genValid = oneof [Number <$> genValid, Text <$> genValid]
  shrinkValid (Number n) = Number <$> shrinkValid n
  shrinkValid (Text s) = Text <$> shrinkValid s

instance (Ord k, GenValid k, GenValid v) => GenValid (Dict k v) where
  genValid = D.fromList <$> genValid
  shrinkValid d = D.fromList <$> shrinkValid (D.toList d)

dict :: [(Int, Int)] -> Dict Int Int
dict = D.fromList

main :: IO ()
main = hspec $ do
  describe "Unit tests" $ do
    it "empty dictionary" $ do
      D.toList (D.empty :: Dict Int Int) `shouldBe` []
      D.lookup 1 (D.empty :: Dict Int Int) `shouldBe` Nothing
    it "strings and numbers in one dictionary" $ do
      let original = D.insert 2 (Number 42) (D.insert 1 (Text "one") D.empty) :: Dict Int Value
          changed = D.insert 2 (Text "two") original
          extended = D.insert 3 (Number 100) changed
      D.lookup 1 original `shouldBe` Just (Text "one")
      D.lookup 2 original `shouldBe` Just (Number 42)
      D.lookup 2 changed `shouldBe` Just (Text "two")
      D.toList extended `shouldBe` [(1, Text "one"), (2, Text "two"), (3, Number 100)]
      D.toList (D.delete 1 original) `shouldBe` [(2, Number 42)]
      isValid original `shouldBe` True
      isValid extended `shouldBe` True
    it "delete root, leaf, absent key and last element" $ do
      let d = dict [(2, 20), (1, 10), (3, 30)]
      D.toList (D.delete 2 d) `shouldBe` [(1, 10), (3, 30)]
      D.toList (D.delete 1 d) `shouldBe` [(2, 20), (3, 30)]
      D.delete 99 d `shouldBe` d
      D.delete 1 (dict [(1, 10)]) `shouldBe` D.empty
    it "fromList keeps last value for duplicate key" $
      D.toList (dict [(1, 10), (1, 20)]) `shouldBe` [(1, 20)]
    it "filter all and none" $ do
      let d = dict [(1, 10), (2, 20)]
      D.filter (const True) d `shouldBe` d
      D.filter (const False) d `shouldBe` D.empty
    it "folds visit values in key order" $ do
      let d = D.fromList [(3, "c"), (1, "a"), (2, "b")] :: Dict Int String
      D.foldr (++) "" d `shouldBe` "abc"
      D.foldl (flip (++)) "" d `shouldBe` "cba"
    it "union keeps left value" $
      D.toList (dict [(1, 10), (2, 20)] <> dict [(2, 99), (3, 30)])
        `shouldBe` [(1, 10), (2, 20), (3, 30)]
    it "equality depends on contents" $ do
      dict [(1, 10), (2, 20), (3, 30)] `shouldBe` dict [(3, 30), (2, 20), (1, 10)]
      (dict [(1, 10)] == dict [(1, 20)]) `shouldBe` False
      (dict [(1, 10)] == dict [(1, 10), (2, 20)]) `shouldBe` False
    it "standard Functor and Foldable instances" $ do
      fmap (+ 1) (dict [(1, 10)]) `shouldBe` dict [(1, 11)]
      sum (dict [(1, 10), (2, 20)]) `shouldBe` 30
    it "AVL remains valid after sorted insertions and deletions" $ do
      let d = dict [(k, k) | k <- [1 .. 1000]]
      isValid d `shouldBe` True
      all isValid (scanl (flip D.delete) d [1 .. 1000]) `shouldBe` True
  describe "Properties (validity)" $ do
    it "generated dictionaries are valid" $ forAllValid $ \d ->
      isValid (d :: Dict Int Value)
    it "shrinking dictionaries preserves validity" $ forAllValid $ \d ->
      all isValid (shrinkValid (d :: Dict Int Value))
    it "left identity" $ forAllValid $ \d ->
      let identity = mempty
       in identity <> (d :: Dict Int Value) == d
    it "right identity" $ forAllValid $ \d ->
      let identity = mempty
       in (d :: Dict Int Value) <> identity == d
    it "associativity" $ forAllValid $ \(a, b, c) ->
      (a <> b) <> (c :: Dict Int Value) == a <> (b <> c)
    it "insert and delete preserve validity and lookup" $ forAllValid $ \(d, k, v) ->
      let added = D.insert k (v :: Value) (d :: Dict Int Value)
          removed = D.delete k added
       in isValid d
            && isValid added
            && isValid removed
            && D.lookup k added == Just v
            && isNothing (D.lookup k removed)
    it "every insertion and deletion preserves AVL invariants" $ forAllValid $ \pairs ->
      let inserted = scanl (\d (k, v) -> D.insert k v d) D.empty pairs
          deleted = scanl (flip D.delete) (dict pairs) (map fst pairs)
       in all isValid (inserted ++ deleted)
    it "union preserves validity" $ forAllValid $ \(a, b) ->
      isValid ((a :: Dict Int Value) <> b)
    it "filter preserves matching entries and validity" $ forAllValid $ \d ->
      let result = D.filter even (d :: Dict Int Int)
       in isValid result && D.toList result == filter (even . snd) (D.toList d)
    it "map preserves keys and validity" $ forAllValid $ \d ->
      let result = D.map negate (d :: Dict Int Int)
       in isValid result && D.toList result == map (second negate) (D.toList d)
    it "folds follow key order" $ forAllValid $ \d ->
      let values = map snd (D.toList (d :: Dict Int Value))
       in D.foldr (:) [] d == values && D.foldl (flip (:)) [] d == reverse values
    it "equality ignores insertion order" $ forAllValid $ \d ->
      D.fromList (reverse (D.toList d)) == (d :: Dict Int Value)
