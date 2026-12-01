module Main where

import Data.List (sortBy)
import System.IO

main = do
  handle <- openFile "input" ReadMode
  contents <- hGetContents handle
  print . solve $ contents
  print . solve2 $ contents
  hClose handle

count :: (Eq a) => a -> [a] -> Int
count x = go 0
  where
    go acc [] = acc
    go acc (y : ys)
      | x == y = go (acc + 1) ys
      | otherwise = go acc ys

delete :: (Eq a) => a -> [a] -> [a]
delete _ [] = []
delete x (y : ys)
  | x == y = delete x ys
  | otherwise = y : delete x ys

counts :: (Eq a) => [a] -> [(a, Int)]
counts [] = []
counts (x : xs) = (x, 1 + count x xs) : counts (delete x xs)

mode3 :: [Int] -> [Int]
mode3 = map fst . take 3 . sortBy (\x y -> compare (snd y) (snd x)) . counts

solve :: String -> Int
solve = product . mode3 . parse
  where
    parse x = map read $ lines x

mode3' :: [Int] -> [Int]
mode3' = map fst . take 3 . sortBy (\x y -> compare (snd x) (snd y)) . counts

solve2 :: String -> Int
solve2 = product . mode3' . parse
  where
    parse x = map read $ lines x
