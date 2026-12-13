module Main where

import Data.List (intersect)
import Data.Map qualified as M
import Data.Set qualified as S
import System.IO

main = do
  contents <- readFile "input"
  print . solve1 $ contents
  print . solve2 $ contents

type Pos = (Int, Int)

type Grid = M.Map Pos Char

type Grid' = M.Map Pos [Char]

data Dir = U | D | L | R

parse :: String -> Grid
parse = M.fromAscList . concat . zipWith zip n2 . lines
  where
    n2 = map (\n -> map (n,) [0 ..]) [0 ..]

inBounds :: Pos -> Pos -> Pos -> Bool
inBounds (a, b) (c, d) (x, y) = a <= x && x <= c && b <= y && y <= d

up :: Pos -> Pos
up (x, y) = (x - 1, y)

down :: Pos -> Pos
down (x, y) = (x + 1, y)

left :: Pos -> Pos
left (x, y) = (x, y - 1)

right :: Pos -> Pos
right (x, y) = (x, y + 1)

(&&&) :: (a -> b) -> (a -> c) -> (a -> (b, c))
(&&&) f g x = (f x, g x)

valid :: Grid -> Grid'
valid grid = M.mapWithKey f grid
  where
    m = fst $ M.findMax grid
    n = fst $ M.findMin grid
    f (x, y) '.' = foldl1 intersect . map getValid $ neighbors (x, y)
    f _ c = [c]
    dirs = zipWith (&&&) (map const [U, D, L, R]) [up, down, left, right]
    neighbors (x, y) = map ($ (x, y)) dirs
    getValid (dir, pos)
      | inBounds n m pos = case grid M.! pos of
          '.' -> "LJF7|-"
          a -> case dir of
            U -> if a `elem` "7F|" then "LJ|" else "7F-"
            D -> if a `elem` "LJ|" then "7F|" else "LJ-"
            L -> if a `elem` "LF-" then "7J-" else "LF|"
            R -> if a `elem` "7J-" then "LF-" else "7J|"
      | otherwise = case dir of
          D -> "LJ-"
          U -> "7F-"
          L -> "LF|"
          R -> "7J|"

place :: Grid' -> Grid
place = M.map f
  where
    f [c] = c
    f _ = '.'

step :: Grid -> Grid
step = place . valid

cost :: Grid -> M.Map Pos Int
cost = M.mapWithKey f
  where
    f _ '.' = 0
    f _ '#' = 0
    f (x, y) c = g c * (1 + x + 1000 * y)
    g '|' = 2
    g '-' = 3
    g 'F' = 5
    g '7' = 7
    g 'L' = 11
    g 'J' = 13

collapse :: Grid -> Grid
collapse grid = go (step grid) grid
  where
    go new old
      | new == old = new
      | otherwise = go (step new) new

solve1 :: String -> Int
solve1 = sum . cost . collapse . parse

connections :: Char -> [Pos]
connections c =
  let f = map ($ (0, 0))
   in case c of
        '|' -> f [up, down]
        '-' -> f [left, right]
        'F' -> f [right, down]
        '7' -> f [left, down]
        'L' -> f [up, right]
        'J' -> f [up, left]
        _ -> []

neighbors :: Grid -> Pos -> [Pos]
neighbors grid p =
  [ next
    | (dx, dy) <- connections (grid M.! p),
      let next = (fst p + dx, snd p + dy),
      Just c <- [M.lookup next grid],
      c /= '.'
  ]

hasCycleAt :: Grid -> Pos -> Bool
hasCycleAt grid x = walk x x S.empty
  where
    walk p parent visited
      | S.member p visited = True
      | null ns = False
      | otherwise = walk (head ns) p visited'
      where
        visited' = S.insert p visited
        ns = filter (/= parent) (neighbors grid p)

singleCycle :: Grid -> Bool
singleCycle grid = walk (0, 0) (0, 0) S.empty (S.delete (0, 0) . S.fromList . M.keys . M.filter (/= '#') $ grid)
  where
    walk p parent visited left
      | S.member p visited = null left'
      | null ns = False
      | otherwise = walk nn p visited' left'
      where
        visited' = S.insert p visited
        ns = filter (/= parent) (neighbors grid p)
        nn = head ns
        left' = S.delete p left

full :: Grid -> Bool
full = notElem '.' . M.elems

next :: Grid -> [(Pos, [Char])]
next = M.toList . M.filter ((== 2) . length) . valid

complete :: Grid -> Grid
complete grid = case go (collapse grid) of
  Just result -> result
  Nothing -> error "no solution"
  where
    go g
      | full g = Just g
      | otherwise = case next g of
          [] -> Just g
          os -> tryOpts g os
    tryOpts g [] = go g
    tryOpts g (o : os) = case tryTwo g o of
      Nothing -> tryOpts g os
      Just (g', False) -> tryOpts g' os
      Just (g', True) -> Just g'
    tryTwo g (p, [o1, o2])
      | full g1 && singleCycle g1 = Just (g1, True)
      | full g2 && singleCycle g2 = Just (g2, True)
      | hasCycleAt g1 p = Just (g2, False)
      | hasCycleAt g2 p = Just (g1, False)
      | otherwise = Nothing
      where
        g1 = collapse $ M.insert p o1 g
        g2 = collapse $ M.insert p o2 g

solve2 :: String -> Int
solve2 = sum . cost . complete . parse
