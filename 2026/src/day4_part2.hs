import qualified Data.List as List
import Text.Read

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Enum, Eq, Ord)
type Constraint = Maybe Color

constraintFromInput :: Char -> Constraint 
constraintFromInput 'r' = Just Red
constraintFromInput 'o' = Just Orange
constraintFromInput 'y' = Just Yellow
constraintFromInput 'g' = Just Green
constraintFromInput 'b' = Just Blue
constraintFromInput 'v' = Just Violet
constraintFromInput '?' = Nothing

parseInput :: String -> [Constraint]
parseInput = map constraintFromInput . concat . lines

constraintEq :: (Constraint, Color) -> Bool
constraintEq (Nothing, _) = True
constraintEq (Just x, y) = x == y

checkSolution :: [Constraint] -> [Color] -> Bool
checkSolution constraints = all id . map constraintEq . zip constraints . cycle

mergeConstraints :: [Constraint] -> [Constraint] -> [Constraint] -> Maybe [Constraint]
mergeConstraints out [] [] = Just (reverse out)
mergeConstraints out (Nothing:xs) (Nothing:ys) = mergeConstraints (Nothing:out) xs ys
mergeConstraints out ((Just x):xs) (Nothing:ys) = mergeConstraints (Just x:out) xs ys
mergeConstraints out (Nothing:xs) ((Just y):ys) = mergeConstraints (Just y:out) xs ys
mergeConstraints out ((Just x):xs) ((Just y):ys) = if x == y then mergeConstraints (Just x:out) xs ys else Nothing

repeatPattern :: Int -> Int -> Constraint -> Int -> [Constraint]
repeatPattern n offset elem length = [if x `mod` n == offset `mod` n then elem else Nothing | x <- [0..length-1]]

normalizeForNPossible :: Int -> Int -> [Constraint] -> [Constraint] -> Bool
normalizeForNPossible _ _ [] _ = True
normalizeForNPossible n offset (Nothing:constraints) out = normalizeForNPossible n (offset+1) constraints out
normalizeForNPossible n offset (x:constraints) out = case merged of Nothing -> False
                                                                    Just newout -> normalizeForNPossible n (offset+1) constraints newout
                                                     where merged = mergeConstraints [] (repeatPattern n offset x (length out)) out

solvableForN :: Int -> [Constraint] -> Bool
solvableForN n constraints = normalizeForNPossible n 0 constraints ((take (length constraints) . repeat) Nothing)

findSolution :: Int -> [Constraint] -> Int
findSolution n constraints = if solvableForN n constraints then n else findSolution (n+1) constraints

solveInput :: [Constraint] -> Int
solveInput = findSolution 1

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
