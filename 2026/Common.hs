module Common where

parseGrid :: String -> (Char -> a) -> [[a]]
parseGrid input parseCell = map (map parseCell) (lines input)

