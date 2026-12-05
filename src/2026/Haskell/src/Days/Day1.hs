module Days.Day1 (solve) where
import           AoCUtils.Days (Solver)
import           Data.List     (sortOn)
import           Data.Map      (Map)
import qualified Data.Map      as Map

-- Counting the frequencies is O(n) multiplied by the complexity of the map update.
-- That complexity is O(log(n)) with a large base, which in practice is ~O(1).
-- Thus, the parsing is O(n).
-- Part 2 involves a revers, which is O(n), but since it's additive the whole thing becomes O(n).
solve :: Solver
solve input = let
  ids = map read $ lines input
  sortedIds = sortIdsByFrequency ids
  part1 = solve1 sortedIds
  part2 = solve2 sortedIds
  in (show part1, show part2)

solve1 :: [Int] -> Int
solve1 = product . take 3 . reverse

solve2 :: [Int] -> Int
solve2 = product . take 3

sortIdsByFrequency :: [Int] -> [Int]
sortIdsByFrequency = map fst . sortOn snd . Map.toList . count

count :: Ord a => [a] -> Map a Int
count = foldr (\k -> Map.insertWith (+) k 1) Map.empty

