module Main (main) where

import AvlDict (Dict)
import qualified AvlDict as D
import Data.Bifunctor (second)
import Data.Maybe (isNothing)
import Data.Validity (isValid)
import Test.Hspec
import Test.Validity (forAllValid)

dict :: [(Int, Int)] -> Dict Int Int
dict = D.fromList

main :: IO ()
main = hspec $ do
  describe "Unit tests" $ do
    it "empty dictionary" $ do
      D.toList (D.empty :: Dict Int Int) `shouldBe` []
      D.lookup 1 (D.empty :: Dict Int Int) `shouldBe` Nothing
    it "string values, replacement and immutability" $ do
      let original = D.fromList [(2, "two"), (1, "one")] :: Dict Int String
          changed = D.insert 2 "second" original
      D.lookup 2 changed `shouldBe` Just "second"
      D.lookup 2 original `shouldBe` Just "two"
      D.toList (D.insert 3 "three" changed) `shouldBe` [(1, "one"), (2, "second"), (3, "three")]
      D.toList (D.map length original) `shouldBe` [(1, 3), (2, 3)]
    it "numeric values and string keys" $ do
      let numbers = D.fromList [("one", 1), ("two", 2), ("three", 3)] :: Dict String Int
      D.lookup "two" numbers `shouldBe` Just 2
      D.toList (D.filter even numbers) `shouldBe` [("two", 2)]
      D.lookup "three" (D.map (* 10) numbers) `shouldBe` Just 30
      D.foldl (+) 0 numbers `shouldBe` 6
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
    it "left identity" $ forAllValid $ \pairs ->
      let d = dict pairs
          identity = mempty
       in identity <> d == d
    it "right identity" $ forAllValid $ \pairs ->
      let d = dict pairs
          identity = mempty
       in d <> identity == d
    it "associativity" $ forAllValid $ \(a, b, c) ->
      (dict a <> dict b) <> dict c == dict a <> (dict b <> dict c)
    it "insert and delete preserve validity and lookup" $ forAllValid $ \(pairs, k, v) ->
      let d = dict pairs
          added = D.insert k v d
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
      isValid (dict a <> dict b)
    it "filter preserves matching entries and validity" $ forAllValid $ \pairs ->
      let d = dict pairs
          result = D.filter even d
       in isValid result && D.toList result == filter (even . snd) (D.toList d)
    it "map preserves keys and validity" $ forAllValid $ \pairs ->
      let d = dict pairs
          result = D.map negate d
       in isValid result && D.toList result == map (second negate) (D.toList d)
    it "folds follow key order" $ forAllValid $ \pairs ->
      let d = dict pairs
          values = map snd (D.toList d)
       in D.foldr (:) [] d == values && D.foldl (flip (:)) [] d == reverse values
    it "equality ignores insertion order" $ forAllValid $ \keys ->
      let pairs = [(k, k) | k <- keys]
       in dict pairs == dict (reverse pairs)
