module Main where

import Data.List (nub)
import System.IO

main = do
  handle <- openFile "input" ReadMode
  contents <- hGetContents handle
  print . solve $ contents
  print . solve2 $ contents
  hClose handle

type Code = String

type Inst = String

compareInst :: Char -> Char -> Bool
compareInst _ '?' = True
compareInst x y = x == y

checkInst :: Code -> Inst -> Bool
checkInst code inst = and $ zipWith compareInst (cycle inst) code

nextInsts :: Char -> Inst -> [Inst]
nextInsts x inst
  | x /= '?' = [inst ++ [x]]
  | otherwise = map (\c -> inst ++ [c]) "roygbv"

-- solveCode :: Code -> Inst
-- solveCode "" = ""
-- solveCode code@(x : xs) = go (nextInsts x "") xs
--   where
--     go insts [] = head insts
--     go insts rem@(y : ys)
--       | not (null valid) = head valid
--       | otherwise = go (concatMap (nextInsts y) insts) ys
--       where
--         valid = filter (checkInst code) insts

solve :: String -> Int
solve = sum . map solveCode . lines

group :: Int -> [a] -> [a]
group n = go n
  where
    go _ [] = []
    go k (y : ys)
      | k == n = y : go 1 ys
      | otherwise = go (k + 1) ys

groups :: Int -> [a] -> [[a]]
groups n xs = map (group n . flip drop xs) [0 .. n - 1]

checkGroup :: Code -> Bool
checkGroup = go ""
  where
    go _ "" = True
    go seen ('?' : xs) = go seen xs
    go "" (x : xs) = go [x] xs
    go seen (x : xs)
      | [x] == seen = go seen xs
      | otherwise = False

solveCode :: Code -> Int
solveCode code = go 1
  where
    go n
      | all checkGroup ys = n
      | otherwise = go (n + 1)
      where
        ys = groups n code

solve2 :: String -> Int
solve2 = solveCode . concat . lines
