module Main where

import System.IO

main = do
  contents <- readFile "input"
  print . solve1 $ contents
  print . solve2 $ contents

type Seed = String

parse :: String -> (Seed, Int, Int)
parse input = (seed, read s, read l)
  where
    [seed, s, l] = map (last . words) $ lines input

pass :: Seed -> String
pass seed = seed ++ concatMap (\n -> reverse $ take n (drop (n - 1) (pass seed))) [1 ..]

solve1 :: String -> String
solve1 input = take l . drop (s - 1) $ pass seed
  where
    (seed, s, l) = parse input

intSqrt :: Integer -> Integer
intSqrt 0 = 0
intSqrt 1 = 1
intSqrt n = newton n
  where
    newton x =
      let y = (x + n `div` x) `div` 2
       in if y >= x then x else newton y

step :: Integer -> Integer
step m
  | tri = k
  | otherwise = k + 1
  where
    s = intSqrt (8 * m + 1)
    k = (s - 1) `div` 2
    tri = s * s == 8 * m + 1

index :: Integer -> Integer -> Integer
index n m
  | m <= n = m
  | otherwise = index n (k - 1 + (k + 1) - j)
  where
    -- m = n + k * (k + 1) / 2 + j
    k = step (m - n)
    j = m - n - (k * (k - 1)) `div` 2

solve2 :: String -> String
solve2 input = map ((seed !!) . (\x -> fromIntegral x - 1) . index (fromIntegral $ length seed)) [s' .. s' + fromIntegral l - 1]
  where
    (seed, s, l) = parse input
    s' = fromIntegral s + 100000000000000
