import Common (parseGrid)
import Data.List (nub, sortBy)
import Data.Maybe (fromJust, isJust, listToMaybe)
import Data.Ord (comparing)
import Control.Monad (msum)
import Debug.Trace (trace)


type Barcode = String
type Program = String

applyProgram :: Program -> Barcode -> Maybe Int
applyProgram _ [] = Just 0
applyProgram (i:prog) (n:bc) = if i == n || n == '?'
  then fmap (+1) (applyProgram prog bc) else Nothing

allColours :: String
allColours = "roygbv"

candidateColours :: Barcode -> String
candidateColours bc =
  let inBc = [c | c <- allColours, c `elem` bc] in if null inBc then allColours else inBc

buildProgram :: Barcode -> Program -> Maybe Program
buildProgram bc sofar = if not (null sofar) && applyProgram (cycle sofar) bc == Just (length bc) then Just sofar
  else if length sofar >= length bc then Nothing
  else let candidates = [sofar ++ [c] | c <- candidateColours bc]
           sortedCandidates = sortBy (comparing length) . map fromJust . filter isJust . map (buildProgram bc) $ candidates in
            listToMaybe sortedCandidates

shortestProgram :: Barcode -> Int
shortestProgram bc = trace ("for barcode: " ++ bc) $ length . fromJust $ buildProgram bc ""

part1 :: [Barcode] -> Int
part1 barcodes = sum . map shortestProgram $ barcodes

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks size as = take size as:(chunks size (drop size as))

chunksCompatible :: [Barcode] -> Bool
chunksCompatible [] = True
chunksCompatible (_:[]) = True
chunksCompatible chunks =
  let firstChars = nub (map head chunks) in
    (length firstChars == 1 || (length firstChars == 2 && elem '?' firstChars))
    && chunksCompatible (filter (not . null) . map (drop 1) $ chunks)

shortestProgram2 :: Barcode -> Int -> Int
shortestProgram2 barcode len =
  if chunksCompatible (chunks len barcode) then len else
    shortestProgram2 barcode (len + 1)

part2 :: [Barcode] -> Int
part2 barcodes = let barcode = concat barcodes in shortestProgram2 barcode 1

main = do
  input <- readFile "day4/input.txt"
  let barcodes = lines input
  putStrLn $ "Part 1: " ++ show (part1 barcodes)
  putStrLn $ "Part 2: " ++ show (part2 barcodes)

