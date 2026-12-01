import qualified Data.Map as Map
import qualified Data.List as List

readInt :: String -> Int
readInt = read

parseInput :: String -> [Int]
parseInput = (map (readInt) . lines)

sortIds :: [(Int, Int)] -> [(Int, Int)]
sortIds = List.sortBy (\(k1, v1) (k2, v2) -> v2 `compare` v1)

countIds :: [Int] -> [(Int, Int)]
countIds = Map.toList . Map.fromListWith (+) . map (\x -> (x, 1))

solveInput :: [Int] -> Int
solveInput = foldl1 (*) . take 3 . map (fst) . reverse . sortIds . countIds

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
