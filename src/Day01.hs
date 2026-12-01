module Day01 (main01) where

import Util
import qualified Data.IntMap.Strict as IntMap

solveA input = product
  $ take 3 $ map fst $ sortOn (negate . snd)
      $ IntMap.toList $ IntMap.fromListWith ((+)) (map (, 1) input)

solveB input = product
  $ take 3 $ map fst $ sortOn snd
      $ IntMap.toList $ IntMap.fromListWith ((+)) (map (, 1) input)

main01 :: IO ()
main01 = do
  input <- map read . filter (\x -> length x > 0) . lines
	  <$> readFile "res/input01" :: IO [Int]
  print $ solveA input
  print $ solveB input
