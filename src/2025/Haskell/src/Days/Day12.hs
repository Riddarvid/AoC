{-# LANGUAGE LambdaCase #-}
{- HLINT ignore "Use head" -}
module Days.Day12 (solve) where

import AoCUtils.Days (Solver)
import Utils (split)
import AoCUtils.Regex (parseUnsignedInts)
import Debug.Trace (traceShow)

-- Idea: We can fild specs that are definitely possible by assigning a 3x3 square to each shape,
-- and comparing that space to the total space. Though I guess that only works if the area sides
-- are divisible by three. But we can round the sides down to the nearest multiple of three.

-- Likewise, we can find areas that are definitely impossible by looking at the total area that would
-- be used by the shapes and comparing that with the total available area. If it's more, then
-- it's definitely impossible.

-- Lastly, when using the approach first described, if the 3x3 are is larger than what is available,
-- we can look at the difference to judge whether it is likely or not that we can fit the shapes.

-- My input has a total of 1000 specs

-- Okay, turns out the filtering removed exactly one candidate

solve :: Solver
solve input =
  let (shapes, regionSpecs) = parseInput input
      part1 = solve1 shapes regionSpecs
   in (show part1, "")

-- List of rows from top to bottom
newtype Shape = Shape {unShape :: [[Bool]]}
  deriving (Show)

data RegionSpec = RS Int Int [Int]
  deriving (Show)

-- Parsing

parseInput :: String -> ([Shape], [RegionSpec])
parseInput input = (map parseShape shapeSegments, map parseRegionSpec specSegments)
  where
    segments = split "" $ lines input
    shapeSegments = init segments
    specSegments = last segments

parseShape :: [String] -> Shape
parseShape shapeLines = Shape $ map (map parseShapeChar) $ tail shapeLines

parseShapeChar :: Char -> Bool
parseShapeChar = \case
  '#' -> True
  '.' -> False
  c -> error ("Illegal shape char: " ++ [c])

parseRegionSpec :: String -> RegionSpec
parseRegionSpec rsLine = RS (ints !! 0) (ints !! 1) (drop 2 ints)
  where
    ints = parseUnsignedInts rsLine

-- Solving

solve1 :: [Shape] -> [RegionSpec] -> Int
solve1 shapes regionSpecs = length undecided'
  where
    (possible, undecided) = span isConfirmedPossible regionSpecs
    (impossible, undecided') = span (isConfirmedImossible shapes) undecided

-- This function is based on all of the shapes fitting in a 3x3 block
isConfirmedPossible :: RegionSpec -> Bool
isConfirmedPossible (RS x y shapeCounts) = shapeArea <= regionArea
  where
    xFloored = x `floorToMultipleOf` 3
    yFloored = y `floorToMultipleOf` 3
    regionArea = xFloored * yFloored
    shapeArea = sum $ map (* 9) shapeCounts

floorToMultipleOf :: Int -> Int -> Int
floorToMultipleOf n d = n - (n `mod` d)


isConfirmedImossible :: [Shape] -> RegionSpec -> Bool
isConfirmedImossible shapes (RS x y shapeCounts) = theoreticalMinShapeArea > regionArea
  where
    regionArea = x * y
    theoreticalMinShapeArea = sum $ zipWith (\shape count -> shapeSize shape * count) shapes shapeCounts

shapeSize :: Shape -> Int
shapeSize = length . concatMap (filter id) . unShape
