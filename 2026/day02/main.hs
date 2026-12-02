module Main where

import Data.List (nub, sortBy)
import System.IO

main = do
  handle <- openFile "input" ReadMode
  contents <- hGetContents handle
  print . solve $ contents
  print . solve2 $ contents
  hClose handle

colorNum :: Char -> Int
colorNum 'r' = 1
colorNum 'o' = 2
colorNum 'y' = 3
colorNum 'g' = 4
colorNum 'b' = 5
colorNum 'v' = 6

nextDistance :: Int -> Int -> Int
nextDistance curr next = (next - curr - 1) `mod` 6 + 1

solve :: String -> Int
solve input = sum $ map (uncurry nextDistance) pairs
  where
    pairs = zip (init nums) (tail nums)
    nums = map colorNum ('r' : init input)

count :: String -> [Int]
count = go 0 0 0 0 0 0
  where
    go r o y g b v [] = [r, o, y, g, b, v]
    go r o y g b v (x : xs)
      | x == 'r' = go (r + 1) o y g b v xs
      | x == 'o' = go r (o + 1) y g b v xs
      | x == 'y' = go r o (y + 1) g b v xs
      | x == 'g' = go r o y (g + 1) b v xs
      | x == 'b' = go r o y g (b + 1) v xs
      | x == 'v' = go r o y g b (v + 1) xs
      | x == '\n' = [r, o, y, g, b, v]

solve2 :: String -> Int
solve2 input = intra + inter
  where
    unique = nub ('r' : init input)
    intra = 6 * (length input - length unique)
    inter = solve $ filter (`elem` unique) "vbgyor"
