module Common where

parseGrid :: String -> (Char -> a) -> [[a]]
parseGrid input parseCell = map (map parseCell) (lines input)

splitOn :: Char -> String -> [String]
splitOn delim string =
  let splitOnInner [] acc = [acc]
      splitOnInner (c:cs) acc
        | c == delim = (acc:splitOnInner cs "")
        | otherwise = splitOnInner cs (acc ++ [c]) in
        splitOnInner string ""

