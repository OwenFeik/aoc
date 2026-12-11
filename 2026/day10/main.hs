import Common
import Data.Ord (comparing)
import Data.List (delete, minimumBy)
import Data.Maybe (fromJust)
import Debug.Trace (trace)
import Data.Map qualified as M
import Data.Set qualified as S
import Prelude hiding (Left, Right)

data Cell = Path | Crystal | Robot | Shelter deriving (Eq, Show);
type Grid = [[Cell]];

parseCell :: Char -> Cell
parseCell '.' = Path
parseCell '#' = Crystal
parseCell '@' = Robot
parseCell 'S' = Shelter

type Coord = (Int, Int)

cellAt :: Grid -> Coord -> Cell
cellAt grid (x, y) = grid !! y !! x

locateCells :: Grid -> Cell -> [Coord]
locateCells g c = [ (x, y)
  | x <- [0..(length (g !! 0) - 1)]
  , y <- [0..length g - 1]
  , cellAt g (x, y) == c ]

onGrid :: Grid -> Coord -> Bool
onGrid grid (x, y) = y >= 0 && x >= 0 && y < length grid && x < length (grid !! 0)

traversable :: Grid -> Coord -> Bool
traversable grid (x, y) = onGrid grid (x, y) && grid !! y !! x /= Crystal

edgesTo :: Grid -> Coord -> [Coord]
edgesTo grid (x, y) = filter (traversable grid)
  [ (x, y - 1), (x - 1, y), (x + 1, y), (x, y + 1) ] -- No diagonals

dijkstraImp :: Grid -> M.Map Coord Int -> [Coord] -> M.Map Coord Int
dijkstraImp _ dist [] = dist
dijkstraImp grid dist queue =
  let u = minimumBy (comparing (\c -> dist M.! c)) queue
      es = edgesTo grid u
      updateDist u v d = if d M.! u + 1 < d M.! v
        then M.insert v (d M.! u + 1) d else d
      dist' = foldr (updateDist u) dist es in
        dijkstraImp grid dist' (delete u queue)

traversableTiles :: Grid -> [Coord]
traversableTiles g = [ (x, y)
  | x <- [0..length (g !! 0) - 1]
  , y <- [0..length g - 1]
  , g !! y !! x /= Crystal ]

dijkstra :: Grid -> Coord -> M.Map Coord Int
dijkstra grid source =
  let inf = 99999
      queue = traversableTiles grid
      dist = foldr (\c m -> M.insert c 9999 m) M.empty queue in
          dijkstraImp grid (M.insert source 0 dist) queue

buildPairings :: [Coord] -> [Coord] -> [[(Coord, Coord)]]
buildPairings (r:[]) (s:[]) = [[(r, s)]]
buildPairings (r:rs) shelters =
  let recurse s = map ((r, s):) $ buildPairings rs (delete s shelters) in
    concat $ map recurse shelters

minStepsGrid :: Grid -> Int
minStepsGrid grid =
  let robots = locateCells grid Robot
      shelters = locateCells grid Shelter
      robotDists = M.fromList $ map (\r -> (r, dijkstra grid r)) robots
      pairings = buildPairings robots shelters
      pairingCost = sum . map (\(r, s) -> robotDists M.! r M.! s)
      best = minimum $ map pairingCost pairings in best

part1 :: [Grid] -> Int
part1 = foldl (*) 1 . map minStepsGrid

findWalls :: Grid -> [Int]
findWalls grid =
  let column x = [grid !! y !! x | y <- [0..length grid - 1]]
      isWall x = all (== Crystal) (column x) in
      [x | x <- [0..length (grid !! 0) - 1], isWall x]


splitGrids :: Grid -> [Grid]
splitGrids grid =
  let walls = findWalls grid
      makeGrid (x1, x2) = [take (x2 - x1) (drop x1 row) | row <- grid]
      segments = zip walls (drop 1 walls) in map makeGrid segments

data Instruction = Up | Down | Left | Right

applyDelta :: Instruction -> Coord -> Coord
applyDelta Up (x, y) = (x, y - 1)
applyDelta Down (x, y) = (x, y + 1)
applyDelta Left (x, y) = (x - 1, y)
applyDelta Right (x, y) = (x + 1, y)

applyInstruction :: Instruction -> Grid -> Coord -> Coord
applyInstruction ins grid at = let at' = applyDelta ins at in
    if traversable grid at' then at' else at


type State = ([Coord], Int)
type Frontier = [State]

instructions :: [Instruction]
instructions =  [Down, Right, Left, Up]

nextState :: [Grid] -> Instruction -> State -> State
nextState grids ins (robots, d) =
  (map (\(g, r) -> applyInstruction ins g r) (zip grids robots), d + 1)

minStepsGrids :: [Grid] -> Frontier -> S.Set [Coord] -> Int
minStepsGrids grids (state@(robots, d):frontier) visited =
  if all (\(g, r) -> cellAt g r == Shelter) (zip grids robots) then d
  else let genStates = map (nextState grids) instructions -- [State -> State]
           adjacent = map (\f -> f state) genStates
           visited' = S.insert robots visited
           unvisited = filter (\(s, _) -> not (S.member s visited')) adjacent
           frontier' = frontier ++ unvisited
          in minStepsGrids grids frontier' visited'

minStepsGrid2 :: Grid -> Int
minStepsGrid2 grid =
  let grids = splitGrids grid
      start = map (\g -> locateCells g Robot !! 0) grids in
    minStepsGrids grids [(start, 0)] S.empty

part2 :: [Grid] -> Int
part2 grids = foldl (*) 1 $ map minStepsGrid2 grids

main = do
  input <- readFile "day10/example.txt"
  let grids = map (parseGrid parseCell) $ split "\n\n" input 
  putStrLn $ "Part 1: " ++ (show (part1 grids))
  putStrLn $ "Part 2: " ++ (show (part2 grids))
  
