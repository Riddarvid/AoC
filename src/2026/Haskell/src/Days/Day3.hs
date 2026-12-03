{-# LANGUAGE TupleSections #-}
module Days.Day3 (solve) where
import AoCUtils.Days (Solver)
import Data.Set (Set)
import AoCUtils.Geometry (Point2 (P2), Point (vectorBetween, moveBy))
import AoCUtils.Matrices (matrixToMapList)
import qualified Data.Set as Set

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
solve1 = countSquares isRightAngle

solve2 :: Set (Point2 Int) -> Int
solve2 = countSquares (\_ _ -> True)

-- Common --------------

-- Each side of a square will result in a hit, so we divide by 4 at the end
countSquares :: (Point2 Int -> Point2 Int -> Bool) -> Set (Point2 Int) -> Int
countSquares isValidPair treeSet = 
  sum (map (uncurry $ countSquaresWithSide treeSet) $ filter (uncurry isValidPair) treePairs) `div` 4
  where
    treeList = Set.toList treeSet
    treePairs = mkPairs treeList

mkPairs :: [a] -> [(a, a)]
mkPairs [] = []
mkPairs (x : xs) = map (x,) xs ++ mkPairs xs

countSquaresWithSide :: Set (Point2 Int) -> Point2 Int -> Point2 Int -> Int
countSquaresWithSide treeSet p1 p2 = 
  length $ filter id [isClockwiseSquare treeSet p1 p2, isClockwiseSquare treeSet p2 p1]

isClockwiseSquare :: Set (Point2 Int) -> Point2 Int -> Point2 Int -> Bool
isClockwiseSquare treeSet p1 p2 = Set.member p3 treeSet && Set.member p4 treeSet
  where
    vector = vectorBetween p1 p2
    rightRotatedVector = rotateRight90 vector
    p3 = p1 `moveBy` rightRotatedVector
    p4 = p2 `moveBy` rightRotatedVector

rotateRight90 :: Point2 Int -> Point2 Int
rotateRight90 (P2 x y) = P2 y (-x)

isRightAngle :: Point2 Int -> Point2 Int -> Bool
isRightAngle (P2 x1 y1) (P2 x2 y2) = x1 == x2 || y1 == y2