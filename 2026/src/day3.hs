import qualified Data.Map as Map
import qualified Data.List as List

-- (Y, X)
type Vec2 = (Int, Int)

readInt :: String -> Int
readInt = read

mapScd :: (b -> c) -> (a, b) -> (a, c)
mapScd f (a, b) = (a, f b)

mapMapScd :: (b -> c) -> [(a, b)] -> [(a, c)]
mapMapScd = map . mapScd

zipTuple :: (a, [b]) -> [(a, b)]
zipTuple (a, b) = zip (repeat a) b

parseInput :: String -> [Vec2]
parseInput = (concat . map zipTuple . mapMapScd (map fst) . mapMapScd (filter ((=='#') . snd)) . mapMapScd (zip [0..]) . zip [0..] . lines)

mapid2 :: ([a] -> a -> a -> b) -> [a] -> [[b]]
mapid2 f x = map (\y -> (map (f x y) x)) x

isTree :: [Vec2] -> Vec2 -> Vec2 -> Bool
isTree trees (y1, x1) (y2, x2) = and [
  y1 > y2,
  x1 == x2,
  elem (y1, x1 + y1 - y2) trees,
  elem (y2, x1 + y1 - y2) trees 
                                     ]

solveInput :: [Vec2] -> Int
solveInput = (length . filter id . concat . mapid2 isTree)

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
