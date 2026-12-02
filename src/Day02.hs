module Day02 (main) where

import Util
import Data.Maybe (fromJust)
import qualified Data.IntMap.Strict as IntMap
import Data.Ord (comparing)

order = "roygbv"
n = length order
idx c = fromJust (elemIndex c order)

dist cur nex = if nex > cur
  then nex - cur
  else nex - cur + n

solveA input = foldl' step 0 input
  where
    step cur c = let
      cur' = cur `mod` n
      nex = idx c
       in cur + dist cur' nex

solveB input = sum $ step freqs 0
  where
    step freqs' i = if IntMap.null freqs'
      then [] 
      else let (j, j_cnt) = maximumBy (comparing $ dist i . fst) $ IntMap.toList freqs'
               dif = (dist i j) + (j_cnt - 1) * n
            in dif : step (IntMap.delete j freqs') j
    freqs = freqIntMap $ map idx input

main :: IO ()
main = do
  input <- trim <$> readFile "res/input02"
  print $ solveA input
  print $ solveB input
