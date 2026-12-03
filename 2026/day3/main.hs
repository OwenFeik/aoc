import Data.List (nub, sort)
import Debug.Trace (trace)
import Data.Ord

data Cell = Tree | Empty deriving Eq
type Map = [[Cell]]

objAt :: Map -> Int -> Int -> Cell
objAt m x y = m !! y !! x

makesSquare :: Map -> Int -> Int -> Int -> Bool
makesSquare m y x1 x2 =
  let dist = x2 - x1
      ymax = length m
      ybot = y + dist in
        if ybot < ymax then
          objAt m x1 ybot == Tree && objAt m x2 ybot == Tree
        else
          False

treeXs :: Map -> Int -> [Int]
treeXs m y = map fst . filter (\((_, c)) -> c == Tree) $ zip [0..] (m !! y)

treePairs :: Map -> Int -> [(Int, Int)]
treePairs m y =
  let trees = treeXs m y in
      [(x1, x2) | x1 <- trees, x2 <- trees, x2 > x1]

lineSquares :: Map -> Int -> Int
lineSquares m y =
  length . filter (\(x1, x2) -> makesSquare m y x1 x2) $ treePairs m y

part1 :: Map -> Int
part1 m = sum . map (lineSquares m) $ [0..length m - 1]

gridToCells :: [[Char]] -> Map
gridToCells lines =
  let charToCell c = if c == '#' then Tree else Empty in
    map (map charToCell) lines

type Point = (Int, Int)
type Square = (Point, Point, Point, Point)

onGrid :: Map -> Point -> Bool
onGrid m (x, y) = x >= 0 && y >= 0 && y < length m && x < length (last m)

objAtPoint :: Map -> Point -> Cell
objAtPoint m (x, y) = objAt m x y

-- 0,0
-- 2,0 (dx = 2, dy = 0)
-- 2,2 (dx = 0, dy = 2) (dy -> dx, dx -> -dy)
-- 0,2 (dx = -2, dy = 0) (dy -> dx, dx -> -dy)
--
-- 1,0
-- 4,1 (dx = 3, dy = 1)
-- 3,4 (dx = -1, dy = 3) (dy -> dx, dx -> -dy)
-- 0,3 (dx = -3, dy = -1) (dy -> dx, dx -> -dy)

finishSquare :: Map -> Point -> Point -> Maybe Square
finishSquare m a@(x1, y1) b@(x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      c = (x2 - dy, y2 + dx)
      d = (fst c - dx, snd c - dy)
      corners@[a', b', c', d'] = sort [a, b, c, d]
      validCorner c = onGrid m c && objAtPoint m c == Tree in
      if all validCorner corners &&  nub corners == corners then
        Just (a', b', c', d') else Nothing

allTrees :: Map -> [Point]
allTrees m =
  let xs = [0..length (last m) - 1]
      ys = [0..length m - 1] in
          [(x, y) | x <- xs, y <- ys, objAt m x y == Tree]

isSquareDupe :: [Square] -> Square -> Bool
isSquareDupe all sq = any (== sq) all

countSquares :: Map -> [Square] -> [(Point, Point)] -> Int
countSquares _ found [] = length found
countSquares m found ((a, b):pairs) =
  case finishSquare m a b of
    Just sq -> if not (isSquareDupe found sq) then
      countSquares m (sq:found) pairs else countSquares m found pairs
    Nothing -> countSquares m found pairs

part2 :: Map -> Int
part2 m = 
  let trees = allTrees m
      pairs = [(a, b) | a <- trees, b <- trees, a /= b] in
        countSquares m [] pairs

main = do
  input <- readFile "day3/input.txt"
  let grid = gridToCells (lines input)
  putStrLn $ "Part 1: " ++ show (part1 grid)
  putStrLn $ "Part 2: " ++ show (part2 grid)

