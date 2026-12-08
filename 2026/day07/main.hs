module Main where

import Data.IntMap.Strict qualified as IM
import Data.List (maximumBy, partition)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Vector qualified as V
import System.IO

main = do
  contents <- readFile "input"
  print . solve1 $ contents
  print . solve2 $ contents

type Pos = (Rational, Rational)

type Map = M.Map String Pos

data Hint = Coord String Pos | Relative String Pos String | Between String String String deriving (Eq, Ord, Show)

readPos :: String -> Pos
readPos xs = (fromInteger $ read a, fromInteger $ read b) where (a, _ : b) = span (/= ',') xs

parseLine :: String -> Hint
parseLine input = case xs of
  "at" : [coords] -> Coord name (readPos coords)
  "between" : x : "and" : [y] -> Between name x y
  coords : "from" : [x] -> Relative name (readPos $ filter (/= '+') coords) x
  where
    (name : "is" : xs) = words input

parse :: String -> [Hint]
parse = map parseLine . lines

initMap :: [Hint] -> Map
initMap = M.fromList . map (\(Coord h pos) -> (h, pos))

step :: String -> Map -> [Hint] -> [Hint] -> [Hint] -> Map
step goal m _ _ _ | M.member goal m = m
step _ m [] [] _ = m
step goal m [] g j
  | length g /= length j = step goal m g [] g
  | otherwise = error "no progress"
step goal m (h : hs) g j = case h of
  Relative a pos b ->
    if member b
      then
        if member a
          then redundant
          else step goal (M.insert a (add (look b) pos) m) hs g j
      else
        if member a
          then step goal (M.insert b (sub (look a) pos) m) hs g j
          else skip
  Between a b c ->
    if member b
      then
        if member c
          then
            if member a
              then redundant
              else step goal (M.insert a (halfway (look b) (look c)) m) hs g j
          else
            if member a
              then step goal (M.insert c (halfway2 a b) m) hs g j
              else skip
      else
        if member c && member a
          then step goal (M.insert b (halfway2 a c) m) hs g j
          else skip
  where
    member = flip M.member m
    look = (m M.!)
    add (x, y) (u, v) = (x + u, y + v)
    sub (x, y) (u, v) = (x - u, y - v)
    halfway (x, y) (u, v) = ((x + u) / 2, (y + v) / 2)
    halfway2 a b = sub (add (look a) (look a)) (look b)
    redundant = step goal m hs g j
    skip = step goal m hs (h : g) j

isCoord (Coord _ _) = True
isCoord _ = False

solve1 :: String -> Pos
solve1 input = (M.! "SHOVEL") $ step "SHOVEL" (initMap coords) hints [] hints
  where
    (coords, hints) = partition isCoord (parse input)

type Vars = M.Map String Int

type Row = (IM.IntMap Rational, Pos)

type Matrix = V.Vector Row

vars :: [Hint] -> Vars
vars hs = M.fromList $ zip (S.toAscList . S.fromList $ concatMap vs hs) [0 ..]
  where
    vs (Coord a _) = [a]
    vs (Relative a _ b) = [a, b]
    vs (Between a b c) = [a, b, c]

initMatrix :: [Hint] -> Matrix
initMatrix hs = V.fromList rows
  where
    vs = vars hs
    n = length vs
    rows = map toRow hs
    emptyRow = V.replicate n 0
    vn v = vs M.! v
    toRow (Coord a pos) = (IM.singleton (vn a) 1, pos)
    toRow (Relative a pos b) = (IM.fromListWith (+) [(vn a, 1), (vn b, -1)], pos)
    toRow (Between a b c) = (IM.fromListWith (+) [(vn a, 2), (vn b, -1), (vn c, -1)], (0, 0))

argmax :: (Ord b) => (a -> b) -> [a] -> Int
argmax f xs = fst . maximumBy (comparing (f . snd)) $ zip [0 ..] xs

swapRows :: Matrix -> Int -> Int -> Matrix
swapRows mat i j = V.update mat $ V.fromList [(i, mat V.! j), (j, mat V.! i)]

unionWith :: (a -> a -> a) -> a -> IM.IntMap a -> IM.IntMap a -> IM.IntMap a
unionWith f d = IM.mergeWithKey (\_ x y -> Just (f x y)) (IM.map (`f` d)) (IM.map (f d))

modifyRow :: Row -> Row -> Rational -> Row
modifyRow (a, pos) _ 0 = (a, pos)
modifyRow (a, (u, v)) (b, (w, z)) f = (IM.filter (/= 0) $ unionWith (\x y -> x - y * f) 0 a b, (u - w * f, v - z * f))

gauss :: Matrix -> Vars -> Matrix
gauss a vs = go a 0 0
  where
    m = length a - 1
    n = length vs - 1
    row mat i = mat V.! i
    entry mat i j = fromMaybe 0 (fst (mat V.! i) IM.!? j)
    go mat h k | h > m || k > n = mat
    go mat h k
      | entry mat imax k == 0 = go mat h (k + 1)
      | otherwise = go mat'' (h + 1) (k + 1)
      where
        imax = h + argmax abs (map (flip (entry mat) k) [h .. m])
        mat' = swapRows mat h imax
        mat'' = V.update mat' $ V.fromList ((h, modifyRow (IM.empty, (0, 0)) (row mat' h) (-1 / entry mat' h k)) : [(i, modifyRow (row mat' i) (row mat' h) f) | i <- [h + 1 .. m], let f = entry mat' i k / entry mat' h k])

solve2 :: String -> Pos
solve2 input = snd $ ref V.! (length ref - 1)
  where
    hints = parse input
    mat = initMatrix hints
    ref = gauss mat (vars hints)
