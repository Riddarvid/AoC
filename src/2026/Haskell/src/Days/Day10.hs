{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

module Days.Day10 (solve) where
import AoCUtils.Days (Solver)
import AoCUtils.Geometry (Point2 (P2), Point (moveBy))
import Data.Set (Set)
import AoCUtils.Dijkstra (dijkstraTarget)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Utils.Split (splitOn)
import Data.List (transpose, find)
import AoCUtils.Matrices (matrixToMapList)
import Data.Maybe (fromJust)

type Pos = Point2 Int

data Section = Section {
  sRobot :: Pos,
  sShelter :: Pos,
  sTiles :: Set Pos 
}

type Region = [Section]

solve :: Solver
solve input = let
  regions = parseRegions input
  part1 = solve1 regions
  in (show part1, "")

-- Parsing ---------------------------------

parseRegions :: String -> [Region]
parseRegions = map parseRegion . splitOn (== "") . lines

parseRegion :: [String] -> Region
parseRegion regionLines = map parseSection sectionLiness
  where
    regionLines' = init $ tail regionLines
    linesTransposed = transpose regionLines'
    linesTransposed' = init $ tail linesTransposed
    sectionLinessTransposed = splitOn (all (== '#')) linesTransposed'
    sectionLiness = map transpose sectionLinessTransposed

parseSection :: [String] -> Section
parseSection input = Section {
    sRobot = robot,
    sShelter = shelter,
    sTiles = tiles
  }
  where
    (mapList, _, _) = matrixToMapList input
    robot = fst $ fromJust $ find (\(_, c) -> c == '@') mapList
    shelter = fst $ fromJust $ find (\(_, c) -> c == 'S') mapList
    tiles = Set.fromList $ map fst $ filter (\(_, c) -> c /= '#') mapList

-- Part 1 ----------------------------------

solve1 :: [Region] -> Int
solve1 = product . map findShortestPathSeparate

findShortestPathSeparate :: Region -> Int
findShortestPathSeparate = sum . map findShortestPathSingle

findShortestPathSingle :: Section -> Int
findShortestPathSingle (Section robot goal tiles) = case Map.lookup goal predMap of
  Nothing -> error "No path found"
  Just (_, cost) -> cost
  where
    predMap = dijkstraTarget neighbors isGoal robot
    neighbors = mkNeighbors tiles
    isGoal = (== goal)

mkNeighbors :: Set Pos -> Pos -> [(Pos, Int)]
mkNeighbors tiles pos = map (\p -> (p, 1)) $ filter (`Set.member` tiles) neighbors
  where
    neighbors = map (moveBy pos) neighborDirs
    neighborDirs = [P2 0 1, P2 0 (-1), P2 1 0, P2 (-1) 0]
