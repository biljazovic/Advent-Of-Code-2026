module Day04 (main) where

import Util
import Data.List.Split (chunksOf)
import Data.Maybe (fromJust)

opt str = fromJust $ find isPeriod $ [1..]
  where
    isPeriod n = all (allSame . filter (/= '?')) $ transpose $ chunksOf n str
    allSame :: Eq a => [a] -> Bool
    allSame l = case l of
      [] -> True
      h : rest -> all (== h) rest

solveA = sum . map opt
solveB = opt . concat

main :: IO ()
main = do
  input <- lines <$> readFile "res/input04"
  print $ solveA input
  print $ solveB input
