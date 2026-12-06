module Main where

import Data.Char (isDigit)
import Data.List (intersect, (\\))
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import System.IO

main = do
  contents <- readFile "input"
  print . solve $ contents
  print . solve2 $ contents

type Light = Int

type Inst = (Light, [Light])

type Graph = M.Map Light [Light]

parseGraph :: String -> Graph
parseGraph = M.fromList . map parseLine . lines
  where
    parseLine l = (read x, read ("[" ++ xs ++ "]"))
      where
        (x, '-' : xs) = span isDigit l

completeGraph :: Graph -> Graph
completeGraph graph = M.foldlWithKey f graph graph
  where
    f g n = foldr (flip (M.insertWith (++)) [n]) g

step :: Graph -> Graph
step graph = M.foldrWithKey removeKey innerGraph edges
  where
    edges = M.filter ((<= 3) . length) graph
    innerGraph = foldr M.delete graph (M.keys edges)
    removeKey k vs g = foldr (M.adjust (filter (/= k))) g vs

solve :: String -> Light
solve input = go graph
  where
    graph = completeGraph . parseGraph $ input
    go g
      | M.size g == 1 = head . M.keys $ g
      | otherwise = go (step g)

type Dist = Int

type Queue = S.Set (Dist, Light)

initQueue :: Graph -> Light -> Queue
initQueue graph start = S.fromList $ map (\k -> (dist k, k)) keys
  where
    keys = M.keys graph
    dist k = if k == start then 0 else 9999999

axes :: Graph -> (Light, [Light], [Light])
axes graph = go (a2 : [a]) (b2 : [b])
  where
    neighbors = (graph M.!)
    (corner, [a, b]) = M.findMin $ M.filter ((== 2) . length) graph
    [an, bn] = map (graph M.!) [a, b]
    [[a2], [b2]] = map (\\ an `intersect` bn) [an, bn]
    go (x2 : x1 : xs) (y2 : y1 : ys) = case length $ neighbors x2 of
      2 -> (corner, reverse (x2 : x1 : xs), reverse (y2 : y1 : ys))
      3 -> go (x3 : x2 : x1 : xs) (y3 : y2 : y1 : ys)
      where
        [x3] = filter ((<= 3) . length . neighbors) (neighbors x2) \\ [x1]
        [y3] = filter ((<= 3) . length . neighbors) (neighbors y2) \\ [y1]

dijkstra :: Graph -> Light -> [Light] -> Int
dijkstra graph start goals = go (initQueue graph start)
  where
    go queue = case S.minView queue of
      Nothing -> 0
      Just ((dist, light), queue')
        | light `elem` goals -> dist
        | otherwise -> go newQueue
        where
          edges = fromJust $ M.lookup light graph
          newQueue = S.map (\(d, l) -> if l `elem` edges then (min (dist + 1) d, l) else (d, l)) queue'

coords :: Graph -> Light -> (Int, Int)
coords graph p = (dijkstra graph p yAxis, dijkstra graph p xAxis)
  where
    (_, xAxis, yAxis) = axes graph

(x1, y1) = (47, 30)

(x2, y2) = (29, 59)

orientations = [\(x, y) -> (x, y), \(x, y) -> (-y, x), \(x, y) -> (-x, -y), \(x, y) -> (y, -x), \(x, y) -> (-x, y), \(x, y) -> (x, -y), \(x, y) -> (-y, -x), \(x, y) -> (y, x)]

findOrientation :: (Int, Int) -> (Int, Int) -> ((Int, Int) -> (Int, Int))
findOrientation = go orientations
  where
    go [] _ _ = undefined
    go (o : os) p q
      | o p == q = o
      | otherwise = go os p q

solve2 :: String -> (Int, Int)
solve2 input = t . o $ coords graph 2026
  where
    graph = completeGraph . parseGraph $ input
    [(u1, v1), (u2, v2)] = map (coords graph) [1, 2]
    o = findOrientation (u2 - u1, v2 - v1) (x2 - x1, y2 - y1)
    t (a, b) = (a + x1 - w, b + y1 - z)
      where
        (w, z) = o (u1, v1)
