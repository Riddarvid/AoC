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

-- i = n (n + 1) / 2 + seedLength ->
-- n ^ 2 + n + 2 (seedLength - i) = 0
findRangeFor :: Int -> Integer -> (Integer, Integer)
findRangeFor seedLength i = (rangeStart, n)
  where
    n = findIteration seedLength i
    n' = n - 1
    rangeStart = (n' * (n' + 1) `div` 2) + toInteger seedLength + 1

findIteration :: Int -> Integer -> Integer
findIteration seedLength i = ceiling ((sqrt (8 * c + 1) - 1) / 2)
  where
    c = fromIntegral (i - toInteger seedLength) :: Double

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
