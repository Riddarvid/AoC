{-# LANGUAGE TupleSections #-}

module Days.Day3 (solve) where

import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point (moveBy, vectorBetween), Point2 (P2))
import           AoCUtils.Matrices (matrixToMapList)
import           Data.Set          (Set)
import qualified Data.Set          as Set

solve :: Solver
solve input = let
  treeSet = parseInput input
  part1 = solve1 treeSet
  part2 = solve2 treeSet
  in (show part1, show part2)

parseInput :: String -> Set (Point2 Int)
parseInput input = Set.fromList $ map fst $ filter (\(_, c) -> c == '#') mapList
  where
    (mapList, _, _) = matrixToMapList $ lines input

solve1 :: Set (Point2 Int) -> Int
solve1 = countSquares vectorIsAlongPositiveXAxis

solve2 :: Set (Point2 Int) -> Int
solve2 = countSquares vectorIsInFirstQuadrant

-- Common --------------

-- O(n^2), but we only consider pairs whose vector falls in the first quadrant,
-- meaning that we discard ~3/4 of the pairs.
countSquares :: (Point2 Int -> Point2 Int -> Bool) -> Set (Point2 Int) -> Int
countSquares isValidPair treeSet =
  length $ filter (uncurry $ isClockwiseSquare treeSet) $ filter (uncurry isValidPair) treePairs
  where
    treeList = Set.toList treeSet
    treePairs = [(x, y) | x <- treeList, y <- treeList]

isClockwiseSquare :: Set (Point2 Int) -> Point2 Int -> Point2 Int -> Bool
isClockwiseSquare treeSet p1 p2 = Set.member p3 treeSet && Set.member p4 treeSet
  where
    vector = vectorBetween p1 p2
    rightRotatedVector = rotateRight90 vector
    p3 = p1 `moveBy` rightRotatedVector
    p4 = p2 `moveBy` rightRotatedVector

rotateRight90 :: Point2 Int -> Point2 Int
rotateRight90 (P2 x y) = P2 y (-x)

vectorIsAlongPositiveXAxis :: Point2 Int -> Point2 Int -> Bool
vectorIsAlongPositiveXAxis p1 p2 = vy == 0 && vx > 0
  where
    P2 vx vy = vectorBetween p1 p2

vectorIsInFirstQuadrant :: Point2 Int -> Point2 Int -> Bool
vectorIsInFirstQuadrant p1 p2 = vx > 0 && vy >= 0
  where
    P2 vx vy = vectorBetween p1 p2
