{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
module Days.Day8 (solve) where
import           AoCUtils.Days  (Solver)
import           AoCUtils.Regex (parseUnsignedInts)

solve :: Solver
solve input = let
  (seed, passwordStart, passwordLength) = parseInput input
  part1 = solve1 seed passwordStart passwordLength
  part2 = solve2 seed passwordStart passwordLength
  in (part1, part2)

parseInput :: String -> (String, Integer, Integer)
parseInput input = case lines input of
  [seedString, startString, lengthString] -> let
    seed = tail $ dropWhile (/= ' ') seedString
    start = head $ parseUnsignedInts startString
    length' = head $ parseUnsignedInts lengthString
    in (seed, start, length')
  _                                       -> error "No parse"

solve1 :: String -> Integer -> Integer -> String
solve1 = findPassword

solve2 :: String -> Integer -> Integer -> String
solve2 seed passwordStart = findPassword seed (passwordStart + 100000000000000)

findPassword :: String -> Integer -> Integer -> String
findPassword seed passwordStart passwordLength = map (findCharForIndex seed) [passwordStart .. passwordStart + passwordLength - 1]

rangesForLength :: Int -> [(Integer, Integer)]
rangesForLength seedLength = iterate (\(i, n) -> (i + n, n + 1)) (toInteger seedLength + 1, 1)

findRangeFor :: Int -> Integer -> (Integer, Integer)
findRangeFor seedLength n = head $ dropWhile (\(start, length') -> start + length' - 1 < n) ranges
  where
    ranges = rangesForLength seedLength

findIndexGeneratedBy :: Int -> Integer -> Integer
findIndexGeneratedBy seedLength n = sourceStart + rangeLength - 1 - offset
  where
    (rangeStart, rangeLength) = findRangeFor seedLength n
    sourceStart = rangeLength
    offset = n - rangeStart

findCharForIndex :: String -> Integer -> Char
findCharForIndex seed = go
  where
    go :: Integer -> Char
    go i
      | i <= seedLengthInteger = seed !! (fromInteger i - 1)
      | otherwise = go $ findIndexGeneratedBy seedLength i
    seedLength = length seed
    seedLengthInteger = toInteger seedLength
