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

isTree trees (y1, x1) (y2, x2) = and [
  y2 > y1,
  x2 >= x1,
  elem (y1 - dx, x1 + dy) trees,
  elem (y2 - dx, x2 + dy) trees 
                                     ]
  where (dy, dx) = (abs (y2 - y1), abs (x2 - x1))

solveInput :: [Vec2] -> Int
solveInput = (length . filter id . concat . mapid2 isTree)

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
