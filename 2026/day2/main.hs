import Data.List (delete)
import Data.Maybe (fromJust)
import Data.Text (pack, strip, unpack)
import Debug.Trace (trace)

type Program = [Char]

waypoints :: [Char]
waypoints = "roygbv"

pos :: Char -> Int
pos 'r' = 0
pos 'o' = 1
pos 'y' = 2
pos 'g' = 3
pos 'b' = 4
pos 'v' = 5
pos c = error (show c)

prevPos :: Char -> Char
prevPos 'r' = 'v'
prevPos 'o' = 'r'
prevPos 'y' = 'o'
prevPos 'g' = 'y'
prevPos 'b' = 'g'
prevPos 'v' = 'b'
prevPos c = error (show c)

dist :: Char -> Char -> Int
dist a b =
  let posA = pos a
      posB = pos b in
      if posB > posA then posB - posA else
        (6 - posA) + posB
        
execute :: Program -> Char -> Int -> Int
execute [] _ d = d
execute (w:ws) at d = 
  let steps = dist at w in execute ws w (steps + d)
  
part1 :: Program -> Int
part1 program = execute program 'r' 0

selectGreedy :: Program -> Char -> Char
selectGreedy [] _ = error "can't select from empty list"
selectGreedy available at =
  if elem at available then at else selectGreedy available (prevPos at)

runGreedy :: Program -> Char -> Int -> Int
runGreedy [] _ d = d
runGreedy prog at d =
  let w = selectGreedy prog at
      steps = dist at w
      prog' = delete w prog in
        runGreedy prog' w (d + steps)

part2 :: Program -> Int
part2 program = runGreedy program 'r' 0

main = do
  input <- readFile "day2/input.txt"
  let program = unpack . strip . pack $ input
  -- let program = "obbvb"
  -- let program = "rybryb"

  putStrLn $ "Part 1: " ++ show (part1 program)
  putStrLn $ "Part 2: " ++ show (part2 program)

