module Main where

import Data.IntSet qualified as IS
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import System.IO

main = do
  contents <- readFile "input"
  print . solve1 $ contents
  print . solve2 $ contents

parse :: String -> [Int -> Int]
parse = map parseLine . lines
  where
    f "<" = (<)
    f ">" = (>)
    parseLine l = case drop 2 $ words l of
      ["acc", "+", n] -> \x -> x + read n
      [n, "+", "acc"] -> \x -> x + read n
      ["acc", "+", n, "if", "acc", c, b] -> \x -> if f c x (read b) then x + read n else x
      [n, "+", "acc", "if", "acc", c, b] -> \x -> if f c x (read b) then x + read n else x
      ["acc", "-", n] -> \x -> x - read n
      [n, "-", "acc"] -> \x -> read n - x
      ["acc", "-", n, "if", "acc", c, b] -> \x -> if f c x (read b) then x + read n else x
      [n, "-", "acc", "if", "acc", c, b] -> \x -> if f c x (read b) then read n - x else x

solve1 :: String -> Int
solve1 = foldl (flip ($)) 2026 . parse

type Interval = (Integer, Integer)

type Inv = Interval -> S.Set Interval

combine :: S.Set Interval -> S.Set Interval
combine = S.fromAscList . go . S.elems
  where
    go ((a, b) : (c, d) : xs)
      | c <= b + 1 = go ((a, d) : xs)
      | otherwise = (a, b) : go ((c, d) : xs)
    go x = x

capL :: Interval -> Integer -> Maybe Interval
capL (a, b) m
  | b < m = Nothing
  | otherwise = Just (max a m, b)

capR :: Interval -> Integer -> Maybe Interval
capR (a, b) m
  | m < a = Nothing
  | otherwise = Just (a, min b m)

parseInv :: String -> [Inv]
parseInv = map parseLine . lines
  where
    f "<" = (<)
    f ">" = (>)
    parseLine :: String -> Inv
    parseLine l = case drop 2 $ words l of
      ["acc", "+", a] -> \(y, z) -> S.singleton (y - read a, z - read a)
      [a, "+", "acc"] -> \(y, z) -> S.singleton (y - read a, z - read a)
      ["acc", "-", a] -> \(y, z) -> S.singleton (y + read a, z + read a)
      [a, "-", "acc"] -> \(y, z) -> S.singleton (read a - z, read a - y)
      ["acc", "+", a, "if", "acc", c, b] -> \(y, z) ->
        case c of
          "<" -> S.fromList $ catMaybes [(y, z) `capL` b', (y - a', z - a') `capR` (b' - 1)]
          ">" -> S.fromList $ catMaybes [(y, z) `capR` b', (y - a', z - a') `capL` (b' + 1)]
        where
          a' = read a
          b' = read b
      [a, "+", "acc", "if", "acc", c, b] -> \(y, z) ->
        case c of
          "<" -> S.fromList $ catMaybes [(y, z) `capL` b', (y - a', z - a') `capR` (b' - 1)]
          ">" -> S.fromList $ catMaybes [(y, z) `capR` b', (y - a', z - a') `capL` (b' + 1)]
        where
          a' = read a
          b' = read b
      ["acc", "-", a, "if", "acc", c, b] -> \(y, z) ->
        case c of
          "<" -> S.fromList $ catMaybes [(y, z) `capL` b', (y + a', z + a') `capR` (b' - 1)]
          ">" -> S.fromList $ catMaybes [(y, z) `capR` b', (y + a', z + a') `capL` (b' + 1)]
        where
          a' = read a
          b' = read b
      [a, "-", "acc", "if", "acc", c, b] -> \(y, z) ->
        case c of
          "<" -> S.fromList $ catMaybes [(y, z) `capL` b', (a' - z, a' - y) `capR` (b' - 1)]
          ">" -> S.fromList $ catMaybes [(y, z) `capR` b', (a' - z, a' - y) `capL` (b' + 1)]
        where
          a' = read a
          b' = read b

solve2 :: String -> Int
solve2 = sum . map (\(x, y) -> fromIntegral $ y - x + 1) . S.toList . foldr (foldMap . (combine .)) (S.singleton (2026, 2026)) . parseInv

test = "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359"
