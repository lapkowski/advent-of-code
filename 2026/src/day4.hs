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

parseInput :: String -> [[Constraint]]
parseInput = map (map constraintFromInput) . lines

constraintEq :: (Constraint, Color) -> Bool
constraintEq (Nothing, _) = True
constraintEq (Just x, y) = x == y

checkSolution :: [Constraint] -> [Color] -> Bool
checkSolution constraints = all id . map constraintEq . zip constraints . cycle

next :: [Color] -> [Color]
next [] = [Red]
next (Violet:list) = Red:(next list)
next (e:list) = (succ e):list

findSolution :: [Constraint] -> [Color] -> [Color]
findSolution constraints n = if checkSolution constraints n then n else findSolution constraints $ next n

solveForConstraints :: [Constraint] -> Int
solveForConstraints constraints = length $ findSolution constraints [Red]

solveInput :: [[Constraint]] -> Int
solveInput = foldl (+) 0 . map (solveForConstraints)

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
