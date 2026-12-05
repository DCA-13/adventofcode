module Main where

import Data.List (nub)
import Data.Set qualified as S
import System.IO

main = do
  -- contents <- readFile "input"
  print solve
  print solve2

append :: Int -> Int -> Int
append n m = 10 * m + n

replace :: Char -> Char -> Int -> Int
replace a b n = read $ go a b (show n)
  where
    go _ _ [] = []
    go a b (x : xs)
      | x == a = b : go a b xs
      | otherwise = x : go a b xs

octal :: Int -> Int
octal 0 = 0
octal n = k + 10 * octal (div (n - k) 8)
  where
    k = mod n 8

bksp :: Int -> Int
bksp n = div n 10

-- [1->9] [0->7] [bksp] [*6] [*9] [9] [2] [oct] [/3]
funcs = [replace '1' '9', replace '0' '7', bksp, (* 6), (* 9), append 9, append 2, octal, flip div 3]

solve :: Int
solve = sum $ nub [(f . g . h) 0 | f <- funcs, g <- funcs, h <- funcs]

cap :: (Int -> Int) -> (Int -> Int)
cap f x
  | f x > 9999 = x
  | otherwise = f x

funcs2 = [id, replace '1' '9', replace '0' '7', bksp, cap (* 6), cap (* 9), cap $ append 9, cap $ append 2, cap octal, flip div 3]

fix :: (Eq a) => (a -> a) -> a -> a
fix f x
  | f x == x = x
  | otherwise = fix f (f x)

step :: S.Set Int -> S.Set Int
step = S.fromList . concatMap (\x -> map ($ x) funcs2) . S.toList

solve2 :: Int
solve2 = sum $ fix step (S.singleton 0)
