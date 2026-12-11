module Common where

import Data.List (isPrefixOf)

parseGrid :: (Char -> a) -> String -> [[a]]
parseGrid parseCell input = map (map parseCell) (lines input)

splitOn :: Char -> String -> [String]
splitOn delim string =
  let splitOnInner [] acc = [acc]
      splitOnInner (c:cs) acc
        | c == delim = (acc:splitOnInner cs "")
        | otherwise = splitOnInner cs (acc ++ [c]) in
        splitOnInner string ""

split :: String -> String -> [String]
split delim string =
  let splitInner [] acc = [acc]
      splitInner s@(c:cs) acc
        | delim `isPrefixOf` s = (acc:splitInner (drop (length delim) s) "")
        | otherwise = splitInner cs (acc ++ [c]) in
        splitInner string ""

