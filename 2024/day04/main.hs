module Main where

import Data.List (tails, transpose)
import System.IO

main = do
  handle <- openFile "input" ReadMode
  contents <- hGetContents handle
  print . solve $ contents
  -- print . solve2 $ contents
  hClose handle

diagonals :: [[a]] -> [[a]]
diagonals xs = diagonals' xs ++ drop 1 (diagonals' $ transpose xs)
  where
    diagonals' ys = transpose $ zipWith drop [0 ..] ys

count :: (a -> Bool) -> [a] -> Int
count = count' 0
  where
    count' acc _ [] = acc
    count' acc f (x : xs) = if f x then count' (acc + 1) f xs else count' acc f xs

countWord' :: String -> String -> Int
countWord' target text = count (startsWith target) (tails text)
  where
    startsWith target xs
      | length xs < length target = False
      | target == take (length target) xs = True
      | otherwise = False

countWord :: String -> [String] -> Int
countWord target text = sum (map (countWord' target) text)

solve :: String -> Int
solve input =
  countXMAS x
    + countXMAS (transpose x)
    + countXMAS (map reverse x)
    + countXMAS (map reverse $ transpose x)
    + countXMAS (diagonals x)
    + countXMAS (diagonals $ reverse x)
    + countXMAS (diagonals $ map reverse x)
    + countXMAS (diagonals . map reverse $ reverse x)
  where
    x = lines input
    countXMAS = countWord "XMAS"
