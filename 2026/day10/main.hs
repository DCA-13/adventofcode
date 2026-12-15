module Main where

import Data.Array
import Data.List (find, minimumBy)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import System.IO

main = do
  contents <- readFile "input"
  print . solve1 $ contents
  print . solve2 $ contents

data Cell = Path | Wall deriving (Eq)

data Cell' = Path' | Wall' | Start | Goal deriving (Eq)

type Pos = (Int, Int)

type Grid = Array Pos Cell

type Grid' = Array Pos Cell'

data Maze = Maze {grid :: Grid, start :: Pos, goal :: Pos}

parseGrid :: [String] -> Grid'
parseGrid ls = array ((0, 0), (n, m)) . concat . zipWith zip n2 . map (map parseCell) $ ls
  where
    n = length ls - 1
    m = length (head ls) - 1
    parseCell '.' = Path'
    parseCell '#' = Wall'
    parseCell '@' = Start
    parseCell 'S' = Goal
    n2 = map (\n -> map (n,) [0 ..]) [0 ..]

isWall :: Grid' -> Int -> Bool
isWall g x = all ((== Wall') . (g !) . (,x)) [0 .. n]
  where
    (_, (n, _)) = bounds g

splitGrid :: Grid' -> [Grid']
splitGrid g = [g' | (a, b) <- limits, let g' = ixmap ((0, 0), (n, b - a)) (\(x, y) -> (x, y + a)) g]
  where
    (_, (n, m)) = bounds g
    walls = filter (isWall g) [0 .. m]
    limits = zip walls (tail walls)

parseMaze :: Grid' -> Maze
parseMaze g = Maze g' start goal
  where
    g' = fmap (\c -> if c == Wall' then Wall else Path) g
    start = fst . fromJust $ find (\(_, val) -> val == Start) (assocs g)
    goal = fst . fromJust $ find (\(_, val) -> val == Goal) (assocs g)

parse :: String -> [[Maze]]
parse = map (map parseMaze . splitGrid . parseGrid) . blocks . lines
  where
    blocks ls = case dropWhile (== "") ls of
      [] -> []
      ls' -> let (l, ls'') = break (== "") ls' in l : blocks ls''

manhattan :: Pos -> Pos -> Int
manhattan (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

prevPath :: (Ord a) => M.Map a a -> a -> [a]
prevPath prevs p = case M.lookup p prevs of
  Nothing -> []
  Just q -> q : prevPath prevs q

aStar :: Maze -> Int
aStar maze = search (S.singleton (heur st, st)) M.empty gInit
  where
    heur = manhattan gl
    gr = grid maze
    st = start maze
    gl = goal maze
    gInit = M.singleton st 0
    search :: S.Set (Int, Pos) -> M.Map Pos Pos -> M.Map Pos Int -> Int
    search open prevs gScore = case S.lookupMin open of
      Nothing -> error "goal not reachable"
      Just (fc, curr)
        | curr == gl -> length $ prevPath prevs curr
        | otherwise -> search open' prevs' g'
        where
          neighbors (x, y) = [p | p <- [(x + 1, y), (x - 1, y), (x, y - 1), (x, y + 1)], gr ! p == Path]
          ns = neighbors curr
          gc = gScore M.! curr
          new = filter (\n -> gc + 1 < M.findWithDefault maxBound n gScore) ns
          open' = foldl (flip S.insert) (S.delete (fc, curr) open) (zip (map (\p -> gc + 1 + heur p) new) new)
          prevs' = foldr (`M.insert` curr) prevs new
          g' = foldr (`M.insert` (gc + 1)) gScore new

solve1 :: String -> Int
solve1 = product . map (sum . map aStar) . parse

aStar' :: [Maze] -> Int
aStar' mazes = search (S.singleton (heur st, st)) M.empty gInit
  where
    heur = maximum . zipWith manhattan gl
    gr = map grid mazes
    st = map start mazes
    gl = map goal mazes
    gInit = M.singleton st 0
    search :: S.Set (Int, [Pos]) -> M.Map [Pos] [Pos] -> M.Map [Pos] Int -> Int
    search open prevs gScore = case S.minView open of
      Nothing -> error "goal not reachable"
      Just ((fc, curr), openRest)
        | curr == gl -> length $ prevPath prevs curr
        | otherwise -> search open' prevs' g'
        where
          ns = filter (/= curr) [zipWith (\g (x, y) -> if g ! (x + dx, y + dy) == Path then (x + dx, y + dy) else (x, y)) gr curr | (dx, dy) <- [(0, 1), (1, 0), (0, -1), (-1, 0)]]
          gc = gScore M.! curr
          new = filter (\n -> gc + 1 < M.findWithDefault maxBound n gScore) ns
          open' = foldl (flip S.insert) openRest (zip (map (\p -> gc + 1 + heur p) new) new)
          prevs' = foldr (`M.insert` curr) prevs new
          g' = foldr (`M.insert` (gc + 1)) gScore new

solve2 :: String -> Int
solve2 = product . map aStar' . parse
