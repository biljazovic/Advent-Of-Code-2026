module Day05 (main) where

import Util
import Data.Digits (digits, unDigits)
import Text.ParserCombinators.ReadP

data Op = Append Int
  | Mult Int | Div Int | Replace Int Int
  | Oct | Bksp | Id
  deriving Show

myDigits b x = if x == 0 then [0] else digits b x

apply :: Op -> Integer -> Integer
apply = \case
  Append (toInteger -> x) -> (+ x) . (* 10)
  Mult (toInteger -> x) -> (* x)
  Div (toInteger -> x) -> (`div` x)
  Replace (toInteger -> x) (toInteger -> x') -> \y ->
    let str = myDigits 10 y
     in unDigits 10 $ map (\c -> if c == x then x' else c) str
  Bksp -> (`div` 10)
  Oct -> \y ->
    let dgs = myDigits 8 y
     in read $ concat $ map show dgs
  Id -> id

parser :: ReadP [Op]
parser = sepBy parseOp' space <* eof
  where
    parseOp' = between (char '[') (char ']') parseOp
    parseOp :: ReadP Op
    parseOp =
      (Mult <$> (string "*" *> parseInt))
       <++ (string "oct" $> Oct)
       <++ (string "bksp" $> Bksp)
       <++ (Div <$> (string "/" *> parseInt))
       <++ (Replace <$> parseInt <*> (string "->" *> parseInt))
       <++ (Append <$> parseInt)

solveA ops = sum . mkUniq $ nums
  where
    nums = [apply p (apply p' (apply p'' 0)) | p <- ops', p' <- ops', p'' <- ops']
    ops' = Id : ops

solveB ops = sum nums
  where
    nums = floodFill neighs [0]
    neighs x = map (flip apply' x) ops
    apply' op x = let y = apply op x
                   in if y > 9999 then x else y

main :: IO ()
main = do
  input <- trim . head . lines <$> readFile "res/input05"
  let ops = fst . head . readP_to_S parser $ input
  print $ solveA ops
  print $ solveB ops
