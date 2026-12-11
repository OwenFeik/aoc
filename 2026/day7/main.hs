import Common (split)
import Data.List (isInfixOf, delete)
import Data.Maybe (catMaybes)
import Debug.Trace (trace)
import Data.Map qualified as M

type Coord = (Int, Int)
type Delta = (Int, Int)
type Node = String
data Desc = At Coord | From Delta Node | Between Node Node deriving Show
type Data = M.Map Node Desc

parseCoord :: String -> Coord
parseCoord s = let [x, y] = split "," s in (read x, read y)

parseDelta :: String -> Delta
parseDelta  = parseCoord . (filter (/= '+'))

parseEntry :: String -> (Node, Desc)
parseEntry e
  | isInfixOf "from" e =
    let [name, rest] = split " is " e
        [coord, from] = split " from " rest in
          (name, From (parseDelta coord) from)
  | isInfixOf "at" e = let [name, coord] = split " is at " e in
    (name, At (parseCoord coord))
  | isInfixOf "between" e =
    let [name, rest] = split " is between " e
        [a, b] = split " and " rest in (name, Between a b)
  | otherwise = error $ "cannot parse entry: " ++ e        

parseInput :: String -> Data
parseInput = M.fromList . map parseEntry . lines

applyDelta :: Coord -> Delta -> Coord
applyDelta (x, y) (dx, dy) = (x + dx, y + dy)

between :: Coord -> Coord -> Coord
between (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

locate :: Data -> Node -> Coord
locate d n = trace n $ case d M.! n of
  At coord -> coord
  From delta node -> applyDelta delta (locate d node)
  Between a b -> between (locate d a) (locate d b)

part1 :: Data -> Coord
part1 locs = locate locs "SHOVEL"

inverseFrom :: (Node,  Desc) -> Maybe (Node, Desc)
inverseFrom (a, (From (dx, dy) b)) = Just (b, From (-dx, -dy) a)
inverseFrom _ = Nothing

addInverseFroms :: Data -> Data
addInverseFroms locs =
  let inverseFroms = catMaybes (map inverseFrom . M.toList $ locs)
      addEntry (node, desc) d = if M.member node d then d else
        M.insert node desc d
  in foldr addEntry locs inverseFroms

-- Issue: keys are not unique. Also there are cycles.

type Graph = (Node, [Desc])

part2 :: Data -> Coord
part2 locs =
  let locs' = addInverseFroms locs
      in locate locs' "HDRPNG"

main = do
  input <- readFile "day7/input.txt"
  let locs = parseInput input
  putStrLn $ "Test: " ++ show (addInverseFroms (M.singleton "PG" (From (18, -198) "X")))
  putStrLn $ "Part 1: " ++ show (part1 locs)
  putStrLn $ "Part 1: " ++ show (part2 locs)

