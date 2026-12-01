import Data.List (nub, sortBy)
import Data.Ord (comparing)

sortByFrequency :: [Int] -> [Int]
sortByFrequency ids =
  let count id = length (filter (== id) ids) in
        sortBy (comparing count) (nub ids)

part1 :: [Int] -> Int
part1 = foldl (*) 1 . take 3 . reverse . sortByFrequency

part2 :: [Int] -> Int
part2 = foldl (*) 1 . take 3 . sortByFrequency

main = do
  input <- readFile "day1/input.txt"
  let ids :: [Int] = map read $ lines input
  putStrLn $ "Part 1: " ++ show (part1 ids)
  putStrLn $ "Part 2: " ++ show (part2 ids)

