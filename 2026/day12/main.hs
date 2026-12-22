module Main where

import Data.Bifunctor (second)
import Data.Map qualified as M
import Data.Set qualified as S
import System.IO

main = do
  contents <- readFile "input"
  print . solve $ contents

type Coord = (Int, Int)

type Room = [(Coord, Char)]

type Graph = M.Map Coord [(Int, Coord)]

parseMund :: [String] -> Graph
parseMund ls = M.fromAscList [((x, y), []) | (x, r) <- zip [0 ..] ls, (y, '.') <- zip [0 ..] r]

parseRec :: [String] -> Room
parseRec ls = [((x, y), c) | (x, r) <- zip [0 ..] ls, (y, c) <- zip [0 ..] r]

parse :: String -> (M.Map Char Room, M.Map Char Graph)
parse input = (rooms, graphs)
  where
    rooms = M.map fst p
    graphs = M.map snd p
    p = M.fromList . blocks $ lines input
    blocks [] = []
    blocks (name : ls) = (name !! 6, (parseRec rec, parseMund mund)) : blocks (drop 2 ls'')
      where
        (rec, ls') = break (== "") (drop 1 ls)
        (mund, ls'') = break (== "") (drop 1 ls')

neighbours :: Graph -> Coord -> [(Int, Coord)]
neighbours g (x, y) = [(1, r) | (dx, dy) <- [(0, 1), (0, -1), (1, 0), (-1, 0)], let { r = (x + dx, y + dy) }, r `M.member` g] ++ (g M.! (x, y))

dijkstra :: Graph -> Coord -> S.Set Coord -> [(Int, Coord)]
dijkstra g st gl = filter ((`S.member` gl) . snd) . dropWhile ((== 0) . fst) $ go S.empty (S.singleton (0, st))
  where
    go v queue = case S.minView queue of
      Nothing -> []
      Just ((cost, r), queue')
        | r `S.member` v -> go v queue'
        | otherwise -> (cost, r) : go v' queue''
        where
          v' = S.insert r v
          queue'' = S.union queue' $ S.fromList [(cost + cost', r) | (cost', r) <- neighbours g r]

edges :: Int -> Graph -> S.Set Coord
edges n = S.filter (\(x, y) -> any (`elem` [0, n - 1]) [x, y]) . M.keysSet

reduce :: Int -> Graph -> Graph
reduce n g = M.fromList $ filter (not . null . snd) [(r, dijkstra g r rs) | let rs = edges n g, r <- S.toList rs]

aStar :: Int -> Graph -> Int
aStar n g = go S.empty $ S.mapMonotonic ((0, 0),) leftEdge
  where
    heur (cost, (x, y)) = ((cost - y, cost), (x, y))
    leftEdge = S.filter ((== 0) . snd) . M.keysSet $ g
    go visited queue = case S.minView queue of
      Nothing -> error "goal unreachable"
      Just (((_, cost), r@(_, y)), queue')
        | y == n - 1 -> cost
        | r `S.member` visited -> go visited queue'
        | otherwise -> go visited' queue''
        where
          visited' = S.insert r visited
          queue'' = S.union queue' $ S.fromList [heur (cost + cost', r) | (cost', r) <- neighbours g r]

expand' :: Int -> Room -> M.Map Char Graph -> Graph
expand' n r gs = M.unions [(M.map . map) (second f) $ M.mapKeysMonotonic f $ gs M.! name | ((x0, y0), name) <- r, let f (x, y) = (x + n * x0, y + n * y0)]

expand :: Int -> M.Map Char Room -> M.Map Char Graph -> M.Map Char Graph
expand n rs gs = M.map (\r -> expand' n r gs') rs
  where
    gs' = M.map (reduce n) gs

solve :: String -> Int
solve input = aStar (19 ^ 10) $ expand' (19 ^ 9) (rooms M.! 'T') $ foldl (\g n -> expand (19 ^ n) rooms g) graphs [1 .. 8]
  where
    (rooms, graphs) = parse input
