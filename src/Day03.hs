module Day03 (main) where

import Util
import qualified Data.Array.IArray as IA
import Control.Applicative (liftA2)

rockPairs input = filter (uncurry (/=)) $ liftA2 (,) pairs_ pairs_
  where
    pairs_ = map fst rocks
    rocks = filter ((== '#') . snd) $ IA.assocs input

solveA input = length squares `div` 4
  where
    squares = filter good pairs
    good (V2 x0 y0, V2 x1 y1) = all ((=='#') . (input IA.!))
      $ [V2 x1 y0, V2 x0 y1]
    pairs = filter (\(V2 x0 y0, V2 x1 y1) -> abs (x0 - x1) == abs (y0 - y1))
      $ rockPairs input

solveB input = length squares `div` 4
  where
    squares = filter good $ rockPairs input
    good (V2 x0 y0, V2 x1 y1) = all ((== Just '#') . (input IA.!?))
      $ [V2 (x1 - dy) (y1 + dx), V2 (x0 - dy) (y0 + dx)]
      where
        dx = x1 - x0
        dy = y1 - y0

main :: IO ()
main = do
  input <- parseMatrix <$> readFile "res/input03"
  print $ solveA input
  print $ solveB input
