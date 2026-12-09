module Main (main) where

import AvlDict (Dict)
import qualified AvlDict as D

main :: IO ()
main = do
  let ages = D.fromList [("bob", 25), ("alice", 31), ("carol", 19)] :: Dict String Int
      more = D.fromList [("dave", 42), ("alice", 0)]
  print ages
  print (D.lookup "alice" ages, D.lookup "eve" ages)
  print (D.insert "eve" 28 ages)
  print (D.delete "bob" ages)
  print (D.filter (>= 20) ages)
  print (D.map (* 2) ages)
  print (D.foldr (+) 0 ages, D.foldl (flip (:)) [] ages)
  print (ages <> more)
  print (D.fromList [(3, 'c'), (1, 'a')] == D.fromList [(1, 'a'), (3, 'c') :: (Int, Char)])
