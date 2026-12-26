{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

module Days.Day10 (solve) where
import AoCUtils.Days (Solver)
import AoCUtils.Geometry (Point2 (P2), Point (moveBy))
import Data.Set (Set)
import AoCUtils.Dijkstra (dijkstraTarget, dijkstraFull)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Utils.Split (splitOn)
import Data.List (transpose, find)
import AoCUtils.Matrices (matrixToMapList)
import Data.Maybe (fromJust)
import AoCUtils.AStar (aStar)
import qualified Data.List.NonEmpty as NE
import Data.Map (Map, (!))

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
  part2 = solve2 regions
  in (show part1, show part2)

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
findShortestPathSingle (Section robot shelter tiles) = case Map.lookup shelter predMap of
  Nothing -> error "No path found"
  Just (_, cost) -> cost
  where
    predMap = dijkstraTarget neighbors isGoal robot
    neighbors = mkNeighbors tiles
    isGoal = (== shelter)

mkNeighbors :: Set Pos -> Pos -> [(Pos, Int)]
mkNeighbors tiles = map (\p -> (p, 1)) . filter (`Set.member` tiles) . neighborsOf

neighborsOf :: Pos -> [Pos]
neighborsOf pos = map (moveBy pos) neighborDirs

neighborDirs :: [Pos]
neighborDirs = [P2 0 1, P2 0 (-1), P2 1 0, P2 (-1) 0]

-- Part 2 --------------------------------

-- Idea: Use A*. Nodes consist of the ordered list of five robot positions.
-- The heuristic is based on the maximum of the shortest path to the goal for each robot.
-- In order to have quick access to the shortest distance for each robot, we will start
-- by running Dijkstra from the shelter to each other point, in order to only need a quick
-- lookup for the cost.

type TogetherState = [Pos]

solve2 :: [Region] -> Int
solve2 = product . map findShortestPathTogether

findShortestPathTogether :: Region -> Int
findShortestPathTogether region = shortestDistance
  where
    (_, shortestDistance) = NE.last shortestPath
    shortestPath = fromJust $ aStar neighbors isGoal heuristic startState
    startState = map sRobot region
    neighbors = mkNeighborsTogether $ map sTiles region
    isGoal = mkIsGoalTogether $ map sShelter region
    distances = map distanceFromShelterToAll region
    heuristic = mkHeuristic distances

distanceFromShelterToAll :: Section -> Map Pos Int
distanceFromShelterToAll (Section _ shelter tiles) = Map.map snd $ dijkstraFull neighbors shelter
  where
    neighbors = mkNeighbors tiles

mkNeighborsTogether :: [Set Pos] -> TogetherState -> [(TogetherState, Int)]
mkNeighborsTogether tiless robots = map (\d -> (moveAll tiless robots d, 1)) neighborDirs

moveAll :: [Set Pos] -> [Pos] -> Pos -> TogetherState
moveAll tiless robots dir = map (uncurry $ tryMove dir) $ zip robots tiless

tryMove :: Pos -> Pos -> Set Pos -> Pos
tryMove dir robot tiles
  | Set.member newRobot tiles = newRobot
  | otherwise = robot
  where
    newRobot = robot `moveBy` dir

mkIsGoalTogether :: [Pos] -> [Pos] -> Bool
mkIsGoalTogether shelters robots = shelters == robots

mkHeuristic :: [Map Pos Int] -> TogetherState -> Int
mkHeuristic shelterDistanceMaps robots = 
  maximum $ map (\(robot, shelterMap) -> shelterMap ! robot) $ zip robots shelterDistanceMaps
