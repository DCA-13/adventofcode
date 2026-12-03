module Main where

import Data.Set qualified as S
import System.IO

main = do
  handle <- openFile "input" ReadMode
  contents <- hGetContents handle
  print . solve $ contents
  print . solve2 $ contents
  hClose handle

type Pos = (Int, Int)

type Trees = S.Set Pos

parse :: [String] -> Trees
parse rows = S.fromList [(r, c) | (r, row) <- zip [0 ..] rows, (c, x) <- zip [0 ..] row, x == '#']

findSquares :: Trees -> Int
findSquares t = S.foldl' f 0 t
  where
    sx = maximum (S.map fst t)
    sy = maximum (S.map snd t)
    f acc (x, y) = acc + length [() | n <- [1 .. min (sx - x) (sy - y)], S.member (x + n, y) t, S.member (x, y + n) t, S.member (x + n, y + n) t]

solve :: String -> Int
solve input = findSquares . parse $ lines input

findSquares2 :: Trees -> Int
findSquares2 t = S.foldl' f 0 t
  where
    sx = maximum (S.map fst t)
    sy = maximum (S.map snd t)
    f acc (x, y) = acc + length [() | (x', y') <- S.toList t, x' >= x, y > y', let n = x' - x, let m = y - y', S.member (x + m, y + n) t, S.member (x' + m, y' + n) t]

solve2 :: String -> Int
solve2 input = findSquares2 . parse $ lines input
