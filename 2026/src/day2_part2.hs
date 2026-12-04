import qualified Data.List as List
import Text.Read

data Instruction = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Enum, Eq, Ord)

nextInstruction :: Instruction -> Instruction
nextInstruction Violet = Red
nextInstruction n = succ n

instructionFromInput :: Char -> Instruction
instructionFromInput 'r' = Red
instructionFromInput 'o' = Orange
instructionFromInput 'y' = Yellow
instructionFromInput 'g' = Green
instructionFromInput 'b' = Blue
instructionFromInput 'v' = Violet

parseInput :: String -> [Instruction]
parseInput = map instructionFromInput

movesToCounter :: Int -> Instruction -> Instruction -> Int
movesToCounter off lhs rhs = if lhs == rhs then off else movesToCounter (off+1) (nextInstruction lhs) rhs

movesTo :: Instruction -> Instruction -> Int
movesTo lhs rhs = if lhs == rhs then movesToCounter 1 (nextInstruction lhs) rhs else movesToCounter 0 lhs rhs

move :: Int -> Instruction -> [Instruction] -> Int
move n state [] = n
move n state (instruction:next) = move (n + (movesTo state instruction)) instruction next

countMatching :: (Eq x) => (x -> Bool) -> [x] -> Int
countMatching f = length . filter f

takeReds :: [Instruction] -> [Instruction]
takeReds n = take (countMatching (==Red) n) (repeat Red)

sortRest :: [Instruction] -> [Instruction]
sortRest = (reverse . List.sort . filter (/= Red))
  
rearangeInstructions :: [Instruction] -> [Instruction]
rearangeInstructions i = concat [takeReds i, sortRest i]

solveInput :: [Instruction] -> Int
solveInput = (move 0 Red . rearangeInstructions)

solve :: String -> Int
solve = (solveInput . parseInput)

main = interact $ show . solve
