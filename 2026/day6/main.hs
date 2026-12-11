import Prelude hiding (Left, Right)
import Common (splitOn)
import Data.Ord (comparing)
import Data.List (delete, find, group, nub, sort, sortBy)
import Data.Map (elems, empty, insert, member, Map, (!))
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Debug.Trace (trace)

type Entry = (Int, [Int])

parseEntry :: String -> Entry
parseEntry line = let [light, connected] = splitOn '-' line in
    (read light, map read (splitOn ',' connected))

-- (7-8)
-- 7--8
--
-- (6-9,8)
-- 7--8--6--9
--
-- (1-4,6)
--       4
--       |
--       1
--       |
-- 7--8--6--9
--
-- (5-7,6,2)
--       4
--       |
--       1
--       |
--    8--6--9
--    |  |
--    7--5--2
--
-- (9-2,4)
--       1--4
--       |  |
--    8--6--9
--    |  |  |
--    7--5--2
--
-- (3-1)
--    3--1--4
--       |  |
--    8--6--9
--    |  |  |
--    7--5--2
--
-- (8-3)
--    3--1--4
--    |  |  |
--    8--6--9
--    |  |  |
--    7--5--2
--
-- Number of connections = (w - 1) * h + (h - 1) * w
-- Square!
-- Number of connections = (l - 1) * l * 2
-- 12 = 2l(l-1) => l = 3
-- 3280 = 2l(l-1) => l = 41
-- Number of connections in grid is equal to number in a filled grid, hence
-- all connections are present. Therefore the central tile is the one with the
-- greatest distance from any other tile.
-- Apply Floyd-Warshall algorithm (O(n^3)) to compute the distance between all
-- pairs of lights and return the light which has the highest distance to any
-- other light.
--
-- A node with 2 adjacent nodes is a corner node.
-- A node with 3 adjacent nodes is an edge node.
-- A node with 4 adjacent nodes is internal.
--
-- Remove all nodes with 2 or 3 adjacent nodes, repeat until only
-- one node remains.

type Dists = Map (Int, Int) Int

floydStep :: (Int, Int, Int) -> Dists -> Dists
floydStep (k, i, j) dist =
  if dist ! (i, j) > dist ! (i, k) + dist ! (k, j) then
    insert (i, j) (dist ! (i, k) + dist ! (k, j)) dist
  else dist

floydWarshall :: [Int] -> Dists -> Dists
floydWarshall vertices distances =
      foldr floydStep distances
        [(k, i, j) | k <- vertices, i <- vertices, j <- vertices]

runFloydWarshall :: [Int] -> [Entry] -> Dists
runFloydWarshall vertices entries =
  let insertNode v g = insert (v, v) 0 g
      dists = foldr insertNode empty vertices
      insertEdge cost v u g = insert (u, v) cost (insert (v, u) cost g)
      insertEdges (v, us) g = foldr (insertEdge 1 v) g us
      dists' = foldr insertEdges dists entries
      notAdjacent = [(u, v) | u <- vertices, v <- vertices,
        not (member (u, v) dists')]
      preFill (u, v) g = insertEdge 9999 u v g
      dists'' = foldr preFill dists' notAdjacent
      in floydWarshall vertices dists''

allDists :: [Int] -> Int -> Dists -> [Int]
allDists vertices v distances = [distances ! (v, u) | u <- vertices, u /= v]

isMiddle :: [Int] -> Dists -> Int -> Bool
isMiddle vertices distances v =
  let dists = allDists vertices v distances
      grouped = group . sort $ dists in
        all (\g -> length g `mod` 4 == 0) grouped

type Edge = (Int, Int)
type Graph = ([Int], [Edge])

mkGraph :: [Entry] -> Graph
mkGraph entries =
  let vertices = nub . concat $ map (\(v, us) -> (v:us)) entries
      edges = concat $ map (\(v, us) -> [(v, u) | u <- us]) entries in
        (vertices, edges)

countEdges :: Graph -> Int -> Int
countEdges (_, edges) v = length $ filter (\(p, q) -> p == v || q == v) edges

shouldRemove :: Graph -> Int -> Bool
shouldRemove g v = let numEdges = countEdges g v in
  numEdges < 4

removeAllExternal :: Graph -> Graph
removeAllExternal g@(vs, es) =
  let external = filter (\v -> countEdges g v < 4) vs
      vs' = filter (not . (`elem` external)) vs
      es' = filter (\(v, u) -> v `elem` vs' && u `elem` vs') es in
        (vs', es')

execPart1 :: Graph -> Int
execPart1 ([v], _) = v
execPart1 g = execPart1 (removeAllExternal g)

part1 :: [Entry] -> Int
part1 entries = execPart1 (mkGraph entries)

-- Map from id to coordinates.
type Grid = Map Int (Int, Int)

data Dir = Right | Down | Left | Up

deltaPos :: Dir -> (Int, Int)
deltaPos Right = (1, 0)
deltaPos Down = (0, 1)
deltaPos Left = (-1, 0)
deltaPos Up = (0, -1)

rotateClockwise :: Dir -> Dir
rotateClockwise Right = Down
rotateClockwise Down = Left
rotateClockwise Left = Up
rotateClockwise Up = Right 

moveDir :: (Int, Int) -> Dir -> (Int, Int)
moveDir (x, y) dir = let (dx, dy) = deltaPos dir in
  (x + dx, y + dy)

findNext :: Graph -> Grid -> Int -> Int
findNext g@(_, es) grid v =
  let edges = filter (\(p, q) -> p == v || q == v) es
      adjacent = map (\(p, q) -> if p == v then q else p) edges
      unvisited = filter (not . (`member` grid)) adjacent
      (next:_) = sortBy (comparing $ countEdges g) unvisited in next

removeVertice :: Graph -> Int -> Graph
removeVertice (vs, es) v = (delete v vs, es)

removeEdges :: Graph -> Int -> Graph
removeEdges (vs, es) v =
  (vs, filter (\(p, q) -> p /= v && q /= v) es)

removeEdge :: Graph -> Int -> Int -> Graph
removeEdge (vs, es) u v =
  (vs, filter (\(p, q) -> (p, q) /= (u, v) && (p, q) /= (v, u)) es)


buildSpiral :: Int -> Graph -> Int -> Dir -> Grid -> Grid
buildSpiral l g@(vs, _) prev dir grid =
  let next = findNext g grid prev
      pos@(x, y) = moveDir (grid ! prev) dir
      isCorner = pos == (l - 1, 0) || pos == (0, l - 1) || pos == (l - 1, l - 1) || pos == (0, l - 1) || moveDir pos dir `elem` elems grid
      dir' = if isCorner then rotateClockwise dir else dir
      grid' = insert next pos grid
      g' = removeVertice g next in
        if null vs then grid else buildSpiral l g' next dir' grid'

rotate90 :: Int -> (Int, Int) -> (Int, Int)
rotate90 l (x, y) = (y, l - x - 1)

isCorrectRotation :: Grid -> Bool
isCorrectRotation grid =
  grid ! 1 == (47, 30) && grid ! 2 == (29, 59) && grid ! 3 == (56, 35)


part2 :: [Entry] -> Int
part2 entries =
  let graph@(vs, es) = mkGraph entries
      corner = fromJust $ find (\v -> countEdges graph v == 2) vs
      vs' = delete corner vs
      l = 41 -- Grid size
      grid = buildSpiral l (vs', es) corner Right (insert corner (0, 0) empty) in
        trace (show grid ++ "\n" ++ show (M.map (rotate90 l) grid)) 0

main = do
  input <- readFile "day6/input.txt"
  let entries = map parseEntry . lines $ input
  putStrLn $ "Part 1: " ++ show (part1 entries)
  putStrLn $ "Part 2: " ++ show (part2 entries)

