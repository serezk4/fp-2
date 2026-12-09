module Main (main) where

import AvlDict (Dict)
import qualified AvlDict as D
import Data.List (nubBy, sortOn)
import Hedgehog (Gen, Property, assert, forAll, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main = defaultMain (testGroup "lab2" [unit, properties])

ints :: [(Int, v)] -> Dict Int v
ints = D.fromList

sample :: Dict Int String
sample = D.fromList [(5, "e"), (2, "b"), (8, "h"), (1, "a"), (9, "i")]

unit :: TestTree
unit =
  testGroup
    "unit"
    [ testCase "empty" $ do
        D.size (D.empty :: Dict Int Int) @?= 0
        D.null (D.empty :: Dict Int Int) @?= True
        D.toList (D.empty :: Dict Int Int) @?= [],
      testCase "singleton" $ D.toList (D.singleton 'x' True) @?= [('x', True)],
      testCase "insert and lookup" $ do
        D.lookup 5 sample @?= Just "e"
        D.lookup 7 sample @?= Nothing
        D.lookup 7 (D.insert 7 "g" sample) @?= Just "g"
        D.size (D.insert 7 "g" sample) @?= 6,
      testCase "insert replaces value" $ do
        D.lookup 5 (D.insert 5 "E" sample) @?= Just "E"
        D.size (D.insert 5 "E" sample) @?= 5,
      testCase "insertWith combines new and old" $
        D.lookup 5 (D.insertWith (++) 5 "E" sample) @?= Just "Ee",
      testCase "delete" $ do
        D.toList (D.delete 5 sample) @?= [(1, "a"), (2, "b"), (8, "h"), (9, "i")]
        D.delete 42 sample @?= sample
        D.delete 1 (D.singleton (1 :: Int) 'a') @?= D.empty,
      testCase "member, findWithDefault, adjust" $ do
        D.member 8 sample @?= True
        D.member 3 sample @?= False
        D.findWithDefault "?" 3 sample @?= "?"
        D.lookup 2 (D.adjust (++ "!") 2 sample) @?= Just "b!",
      testCase "toList is sorted by key" $
        D.keys sample @?= [1, 2, 5, 8, 9],
      testCase "fromList keeps the last duplicate" $
        D.toList (ints [(1, 'a'), (1, 'b')]) @?= [(1, 'b')],
      testCase "filter" $ do
        D.toList (D.filter (> "c") sample) @?= [(5, "e"), (8, "h"), (9, "i")]
        D.keys (D.filterWithKey (\k _ -> even k) sample) @?= [2, 8],
      testCase "map" $ do
        D.elems (D.map length sample) @?= [1, 1, 1, 1, 1]
        D.toList (D.mapWithKey (\k v -> show k ++ v) (ints [(1, "a")])) @?= [(1, "1a")],
      testCase "foldr and foldl order" $ do
        D.foldr (++) "" sample @?= "abehi"
        D.foldl (flip (++)) "" sample @?= "iheba"
        D.foldrWithKey (\k _ acc -> k : acc) [] sample @?= [1, 2, 5, 8, 9]
        D.foldlWithKey (\acc k _ -> acc - k) 0 sample @?= -25,
      testCase "union is left-biased" $
        D.toList (ints [(1, 'a'), (2, 'b')] <> ints [(2, 'X'), (3, 'c')])
          @?= [(1, 'a'), (2, 'b'), (3, 'c')],
      testCase "unionWith" $
        D.toList (D.unionWith (+) (ints [(1, 1), (2, 2)]) (ints [(2, 10 :: Int)]))
          @?= [(1, 1), (2, 12)],
      testCase "mempty" $ (mempty :: Dict Int Int) @?= D.empty,
      testCase "equality ignores tree shape" $
        D.fromList [(k, ()) | k <- [1 .. 100 :: Int]] @?= D.fromList [(k, ()) | k <- [100, 99 .. 1]],
      testCase "inequality" $ do
        assertBool "different values" (D.insert 1 "z" sample /= sample)
        assertBool "different size" (D.delete 1 sample /= sample),
      testCase "ordering" $ do
        compare (ints [(1, 'a')]) (ints [(1, 'b')]) @?= LT
        compare (ints [(1, 'a')]) (ints [(1, 'a'), (2, 'b')]) @?= LT
        compare (ints [(2, 'a')]) (ints [(1, 'a'), (2, 'b')]) @?= GT,
      testCase "show" $ show (ints [(2, 'b'), (1, 'a')]) @?= "fromList [(1,'a'),(2,'b')]",
      testCase "Functor, Foldable, Traversable" $ do
        D.elems (fmap (+ 1) (ints [(1, 1), (2, 2)])) @?= [2, 3 :: Int]
        sum sample' @?= 25
        length sample' @?= 5
        maximum sample' @?= 9
        elem 8 sample' @?= True
        fmap D.elems (traverse (\v -> if v > 0 then Just v else Nothing) sample') @?= Just [1, 2, 5, 8, 9]
        traverse (\v -> if v > 1 then Just v else Nothing) sample' @?= Nothing,
      testCase "polymorphic keys and values" $ do
        D.lookup "b" (D.fromList [("a", [1 :: Int]), ("b", [2, 3])]) @?= Just [2, 3]
        D.keys (D.fromList [(Just 'x', ()), (Nothing, ())]) @?= [Nothing, Just 'x'],
      testCase "sorted inserts keep the tree balanced" $
        assertBool "valid" (D.valid (D.fromList [(k, ()) | k <- [1 .. 1000 :: Int]]))
    ]
  where
    sample' = D.fromList [(k, k) | k <- [5, 2, 8, 1, 9 :: Int]]

genKey :: Gen Int
genKey = Gen.int (Range.linear (-50) 50)

genPairs :: Gen [(Int, Int)]
genPairs = Gen.list (Range.linear 0 60) ((,) <$> genKey <*> Gen.int (Range.linear 0 9))

genDict :: Gen (Dict Int Int)
genDict = D.fromList <$> genPairs

data Op = Insert Int Int | Delete Int | Filter Int | Union [(Int, Int)]
  deriving (Show)

genOp :: Gen Op
genOp =
  Gen.frequency
    [ (5, Insert <$> genKey <*> Gen.int (Range.linear 0 9)),
      (4, Delete <$> genKey),
      (1, Filter <$> Gen.int (Range.linear 0 9)),
      (1, Union <$> genPairs)
    ]

type Model = [(Int, Int)]

modelOf :: [(Int, Int)] -> Model
modelOf = sortOn fst . nubBy (\a b -> fst a == fst b) . reverse

applyOp :: Op -> Dict Int Int -> Dict Int Int
applyOp (Insert k v) = D.insert k v
applyOp (Delete k) = D.delete k
applyOp (Filter x) = D.filter (/= x)
applyOp (Union ps) = (<> D.fromList ps)

applyModel :: Op -> Model -> Model
applyModel (Insert k v) m = modelOf (m ++ [(k, v)])
applyModel (Delete k) m = filter ((/= k) . fst) m
applyModel (Filter x) m = filter ((/= x) . snd) m
applyModel (Union ps) m = modelOf (modelOf ps ++ m)

isValid :: Dict Int Int -> Bool
isValid = D.valid

properties :: TestTree
properties =
  testGroup
    "properties"
    [ testGroup
        "monoid"
        [ testProperty "left identity" $ property $ do
            a <- forAll genDict
            let identity = mempty
            identity <> a === a,
          testProperty "right identity" $ property $ do
            a <- forAll genDict
            let identity = mempty
            a <> identity === a,
          testProperty "associativity" $ property $ do
            a <- forAll genDict
            b <- forAll genDict
            c <- forAll genDict
            (a <> b) <> c === a <> (b <> c)
        ],
      testProperty "AVL invariants hold after any operations" propValid,
      testProperty "agrees with list model" propModel,
      testProperty "lookup after insert" $ property $ do
        d <- forAll genDict
        k <- forAll genKey
        D.lookup k (D.insert k 100 d) === Just 100
        D.lookup k (D.delete k d) === Nothing,
      testProperty "equality does not depend on insertion order" $ property $ do
        ps <- forAll genPairs
        shuffled <- forAll (Gen.shuffle (modelOf ps))
        D.fromList ps === D.fromList shuffled,
      testProperty "Eq and Ord agree with toList" $ property $ do
        a <- forAll genDict
        b <- forAll genDict
        (a == b) === (D.toList a == D.toList b)
        compare a b === compare (D.toList a) (D.toList b),
      testProperty "functor laws" $ property $ do
        d <- forAll genDict
        D.map id d === d
        D.map ((* 2) . (+ 1)) d === D.map (* 2) (D.map (+ 1) d),
      testProperty "filter keeps exactly matching pairs" $ property $ do
        d <- forAll genDict
        x <- forAll (Gen.int (Range.linear 0 9))
        let f = D.filter (> x) d
        assert (isValid f)
        D.toList f === filter ((> x) . snd) (D.toList d),
      testProperty "folds traverse keys in ascending order" $ property $ do
        d <- forAll genDict
        let vs = map snd (D.toList d)
        D.foldr (:) [] d === vs
        D.foldl (flip (:)) [] d === reverse vs
        D.foldr (-) 0 d === foldr (-) 0 vs
        D.foldl (-) 0 d === foldl (-) 0 vs
    ]

propValid :: Property
propValid = property $ do
  ops <- forAll (Gen.list (Range.linear 0 200) genOp)
  let steps = scanl (flip applyOp) D.empty ops
  assert (all isValid steps)

propModel :: Property
propModel = property $ do
  ops <- forAll (Gen.list (Range.linear 0 200) genOp)
  let d = foldl (flip applyOp) D.empty ops
      m = foldl (flip applyModel) [] ops
  D.toList d === m
  D.size d === length m
