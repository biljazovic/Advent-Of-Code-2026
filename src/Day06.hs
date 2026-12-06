module Day06 (main) where

import Util
import Data.List.Split (splitOneOf)

import Data.Graph.Inductive.Graph ( Graph(mkGraph) )
import Data.Graph.Inductive.PatriciaTree ( Gr )
import qualified Data.Graph.Inductive.Graph as Graph
import qualified Data.Graph.Inductive.Query.SP as SP
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Set as Set
import Data.Maybe (fromJust)
import Numeric.LinearAlgebra

parse :: String -> (Int, [Int])
parse str = let (x : xs) = map read $ splitOneOf "-," str
             in (x, xs)

mkGraf :: [(Int, [Int])] -> Gr () Int
mkGraf input = mkGraph nodes edges
  where
    xs = mkUniq $ concat $ map (\(y, ys) -> y : ys) input
    nodes = map (, ()) xs
    edges = map (\(x, y) -> (x, y, 1)) $ concat $ map (\(y, ys) -> map ((y,)) ys ++ map ((,y)) ys) input

dim :: Gr () Int -> Int
dim = (+ (-1)) . round . sqrt . fromIntegral . Graph.order

corners :: Gr () Int -> [Int]
corners graf = mapa IntMap.! 2
  where
    mapa = IntMap.fromListWith (++) $ map (\n -> ((`div` 2) . length . Graph.neighbors graf $ n, [n])) $ Graph.nodes graf

solveA input = foldl1 Set.intersection $ map distn $ corners graf
  where
    distn p = Set.fromList $ map fst $ filter ((== n) . snd) dists
      where
        dists = concat $ map Graph.unLPath $ SP.spTree p graf
    n = dim graf
    graf = mkGraf input

coord :: Gr () Int -> Int -> V2 Int
coord graf p = V2 (argmin xoxo) (minimum xoxo)
  where
    n = dim graf
    cs = corners graf
    p0 = head cs
    p1 = head $ filter (\p' -> SP.spLength p0 p' graf == Just n) cs
    Just p01 = SP.sp p0 p1 graf
    xoxo = map (\p' -> fromJust $ SP.spLength p' p graf) p01

toDouble :: V2 Int -> V2 Double
toDouble (V2 x y) = V2 (fromIntegral x) (fromIntegral y)

affine :: [V2 Double] -> [V2 Double] -> Matrix Double
affine src dst = fromJust $ linearSolve matA matB
  where
    matA = (3 >< 3) $ concat [ [x, y, 1] | V2 x y <- src ]
    matB = (3 >< 2) $ concat [ [u, v] | V2 u v <- dst ]

solveB input = ((1 >< 3) [x2026, y2026, 1]) Numeric.LinearAlgebra.<> aff
  where
    points = [(1, V2 47 30), (2, V2 29 59), (3, V2 56 35)]
    graf = mkGraf input
    aff = affine (map (toDouble . coord graf . fst) points) (map snd points)
    V2 x2026 y2026 = toDouble $ coord graf 2026

main :: IO ()
main = do
  input <- map parse . filter (not . emptyLine) . lines <$> readFile "res/input06"
  print $ solveA input
  print $ solveB input
