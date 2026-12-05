import Common (splitOn)
import Data.Char (isDigit, digitToInt, intToDigit)
import Data.Set (toList, fromList, empty, member, singleton, insert, union, unions, Set)
import Debug.Trace (trace)
import Numeric (showOct)

data Button =
  Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | Octal
  | Backspace deriving Show

parseButtonInner :: String -> Button
parseButtonInner ('*':num) = Multiply (read num)
parseButtonInner ('/':num) = Divide (read num)
parseButtonInner (a:'-':'>':b) = Replace (digitToInt a) (read b)
parseButtonInner "oct" = Octal
parseButtonInner "bksp" = Backspace
parseButtonInner num = Append (read num)

parseButton :: String -> Button
parseButton button =
  let label = take (length button - 2) (drop 1 button) in
     parseButtonInner label

parseButtons :: String -> [Button]
parseButtons buttons = map parseButton $ splitOn ' ' buttons

applyButton :: String -> Button -> String
applyButton "0" (Append num) = show num
applyButton s (Append num) = s ++ (show num)
applyButton s (Multiply num) = show $ (read s) * num
applyButton s (Divide num) = show $ (read s) `div` num
applyButton s (Replace a b) =
  map (\c -> if digitToInt c == a then intToDigit b else c) s
applyButton s Octal = showOct (read s) ""
applyButton (c:[]) Backspace = "0"
applyButton s Backspace = take (length s - 1) s

explore :: [Button] -> Int -> String -> Set String
explore _ 0 s = singleton s
explore buttons presses display =
  let results = map (applyButton display) buttons in
    unions $ map (explore buttons (presses - 1)) results

part1 :: [Button] -> Int
part1 buttons = sum . map read . toList $ explore buttons 3 "0"
    
explore2 :: [Button] -> String -> Set String -> Set String
explore2 buttons display visited =
  let reachable = map (applyButton display) buttons
      valid = filter ((<= 4) . length) reachable
      unvisited = filter (not . (flip member) visited) valid
      visited' = union visited (fromList unvisited) in
        if null unvisited then visited else
          foldr (explore2 buttons) visited' unvisited

part2 :: [Button] -> Int
part2 buttons = sum . map read . toList $ explore2 buttons "0" empty

main = do
  input <- readFile "day5/input.txt"
  let buttons = parseButtons (lines input !! 0)
  putStrLn $ "Part 1: " ++ show (part1 buttons)
  putStrLn $ "Part 2: " ++ show (part2 buttons)

