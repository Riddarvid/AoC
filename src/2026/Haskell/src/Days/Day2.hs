module Days.Day2 (solve) where
import           AoCUtils.Days      (Solver)
import           Data.List          (elemIndex)
import           Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import           Data.Map           (Map)
import qualified Data.Map           as Map
import           Data.Maybe         (fromJust, fromMaybe)

solve :: Solver
solve input = let
  program = init input
  part1 = solve1 program
  part2 = solve2 program
  in (show part1, show part2)

-- Here, we simply iterate over the input, calculating one distance per character in the input. Hence, O(n).
solve1 :: [Char] -> Int
solve1 = totalDistance

totalDistance :: [Char] -> Int
totalDistance = snd . foldl move ('r', 0)

move :: (Char, Int) -> Char -> (Char, Int)
move (current, distance) next = (next, distance + distanceBetween current next)

distanceBetween :: Char -> Char -> Int
distanceBetween current next = case (iNext - iCurrent) `mod` 6 of
  0 -> 6
  n -> n
  where
    iCurrent = waypointToInt current
    iNext = waypointToInt next

waypointToInt :: Char -> Int
waypointToInt = fromJust . (`elemIndex` NE.toList waypointPattern)

waypointPattern :: NonEmpty Char
waypointPattern = NE.fromList "roygbv"

optimalOrder :: String
optimalOrder = NE.head waypointPattern : reverse (NE.tail waypointPattern)

-- Technically we could use a more efficient representation of the program now,
-- but I'll keep the inefficient one in order to be able to reuse part 1.
-- The optimization is O(n) + C(solve1), which is O(n).
solve2 :: [Char] -> Int
solve2 = totalDistance . optimizeProgram

optimizeProgram :: [Char] -> [Char]
optimizeProgram program = concatMap (expandInstruction instructionCounts) optimalOrder
  where
    instructionCounts = count program

count :: Ord a => [a] -> Map a Int
count = foldr (\k -> Map.insertWith (+) k 1) Map.empty

expandInstruction :: Map Char Int -> Char -> [Char]
expandInstruction frequencyMap c = replicate n c
  where
    n = fromMaybe 0 (Map.lookup c frequencyMap)
