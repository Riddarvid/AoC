{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
{-# LANGUAGE InstanceSigs #-}

module Days.Day12 (solve) where
import AoCUtils.Days (Solver)
import AoCUtils.Geometry (Point2 (P2), Point (moveBy, scaleBy))
import Data.Set (Set)
import Utils.Split (chunks)
import AoCUtils.Matrices (matrixToMapList)
import qualified Data.Set as Set
import Data.List (delete, intercalate)
import Data.Maybe (mapMaybe)
import AoCUtils.Graphs (bfsExplore, BfsState (bfsNLayers), Goal (GTarget))
import Data.Map (Map, (!))
import qualified Data.Map as Map
import AoCUtils.Dijkstra (dijkstraFull)

type Pos = Point2 Integer

data Room = Room {
  rIdentifier :: Char,
  rRecursiveMap :: [[Char]],
  rMundaneMap :: Set Pos
}

instance Show Room where
  show :: Room -> String
  show = showRoom

showRoom :: Room -> String
showRoom room = "Room: " ++ [identifier] ++ 
  "\n\n" ++ showRecursiveMap recursive ++ 
  "\n\n" ++ showMundaneMap mundane ++
  "\n\n"
  where
    identifier = rIdentifier room
    recursive = rRecursiveMap room
    mundane = rMundaneMap room

showRecursiveMap :: [[Char]] -> [Char]
showRecursiveMap = unlines

showMundaneMap :: Set Pos -> [Char]
showMundaneMap tiles = "Walkable tiles: " ++ show (Set.size tiles)

solve :: Solver
solve input = let
  (roomMap, roomSize) = parseRooms input
  expanded = deployRecursively roomSize roomMap 1 'T'
  in (show expanded, "")

-- Returns the list of rooms plus the room size.
parseRooms :: String -> (Map Char Room, Int)
parseRooms input = (roomMap, roomSize)
  where
    lines' = lines input
    roomSize = findRoomSize lines'
    roomLineCount = 2 * roomSize + 5
    roomChunks = chunks roomLineCount $ lines'
    roomList = map (parseRoom roomSize) roomChunks
    roomMap = Map.fromList $ map (\r -> (rIdentifier r, r)) roomList

findRoomSize :: [String] -> Int
findRoomSize inputLines = length roomLines
  where
    inputLines' = drop 2 inputLines
    roomLines = takeWhile (/= "") inputLines'

parseRoom :: Int -> [String] -> Room
parseRoom roomSize roomLines = Room {
  rIdentifier = parseIdLine idLine,
  rRecursiveMap = recursiveLines,
  rMundaneMap = parseMundaneMap mundaneLines
}
  where
    idLine = head roomLines
    recursiveLines = take roomSize $ drop 2 roomLines
    mundaneLines = take roomSize $ drop (3 + roomSize) roomLines

parseIdLine :: String -> Char
parseIdLine = head . drop 1 . dropWhile (/= '"')

parseMundaneMap :: [String] -> Set Pos
parseMundaneMap inputLines = Set.fromList $ map (fmap toInteger . fst) $ filter (\(_, c) -> c == '.') mapList
  where
    (mapList, _, _) = matrixToMapList inputLines

-- Solutions ------------------

deployMundane :: Int -> Map Char Room -> Char -> AdjacencyMap
deployMundane roomSize roomMap roomId = deployMundane' roomSize $ rMundaneMap room
  where
    room = roomMap ! roomId

-- Repeats work, but I think this is negligible if we use memoization.
deployMundane' :: Int -> Set Pos -> AdjacencyMap
deployMundane' roomSize pathTiles = Map.fromListWith (Set.union) $ 
  concatMap (calculateMundaneDistances pathTiles roomSize) $
  mkMundaneExits roomSize

mkMundaneExits :: Int -> [Pos]
mkMundaneExits roomSize = [
  P2 center 0,
  P2 maxIndex center,
  P2 center maxIndex,
  P2 0 center
  ]
  where
    roomSize' = toInteger roomSize
    maxIndex = roomSize' - 1
    center = maxIndex `div` 2

calculateMundaneDistances :: Set Pos -> Int -> Pos -> [(Pos, Set (Pos, Int))]
calculateMundaneDistances pathTiles roomSize startPos =
  mapMaybe (calculateMundaneDistances' pathTiles startPos) otherPoss
  where
    otherPoss = delete startPos $ mkMundaneExits roomSize

calculateMundaneDistances' :: Set Pos -> Pos -> Pos -> Maybe (Pos, Set (Pos, Int))
calculateMundaneDistances' pathTiles start end = case bfsExplore start goal adjacency of
  Nothing -> Nothing
  Just bfsState -> Just $ (start, Set.singleton (end, fromInteger $ bfsNLayers bfsState))
  where
    goal = GTarget end
    adjacency = mkMundaneAdjacency pathTiles

mkMundaneAdjacency :: Set Pos -> Pos -> [Pos]
mkMundaneAdjacency tiles = filter (`Set.member` tiles) . neighborsOf

neighborsOf :: Pos -> [Pos]
neighborsOf pos = map (moveBy pos) neighborDirs

neighborDirs :: [Pos]
neighborDirs = [P2 0 1, P2 0 (-1), P2 1 0, P2 (-1) 0]

type AdjacencyMap = Map Pos (Set (Pos, Int))

showGraphs :: [[AdjacencyMap]] -> String
showGraphs = intercalate "\n---------------\n\n" . map (intercalate "\n" . map showGraph)

showGraph :: AdjacencyMap -> String
showGraph graph
  | Map.size graph == 0 = "No paths\n"
  | otherwise = showNonEmptyGraph graph

showNonEmptyGraph :: AdjacencyMap -> String
showNonEmptyGraph = unlines . map (uncurry showAdjacencyEntry) . Map.toAscList

showAdjacencyEntry :: Pos -> Set (Pos, Int) -> String
showAdjacencyEntry p adjacent = show p ++ " -> " ++ showAdjacent adjacent

showAdjacent :: Set (Pos, Int) -> [Char]
showAdjacent = intercalate ", " . map (uncurry showSingleAdjacent) . Set.toAscList

showSingleAdjacent :: Pos -> Int -> [Char]
showSingleAdjacent p cost = show p ++ ": " ++ show cost

deployRecursively :: Int -> Map Char Room -> Int -> Char -> AdjacencyMap
deployRecursively roomSize roomMap recursionDepth roomId
  | recursionDepth == 0 = deployMundane roomSize roomMap roomId
  | otherwise = mergeExpanded roomSize recursionDepth expandedSubRooms
  where
    expansionFunction = deployRecursively roomSize roomMap (recursionDepth - 1)
    room = roomMap ! roomId
    subRooms = map (map (roomMap !)) $ rRecursiveMap room
    expandedSubRooms = map (map (expansionFunction . rIdentifier)) subRooms

-- We only care about the nodes along the edges of the map.
-- We need to have edges between all of them.
mergeExpanded :: Int -> Int -> [[AdjacencyMap]] -> AdjacencyMap
mergeExpanded roomSize recursionDepth = 
  reduceToSideNodes roomSize recursionDepth . 
  buildIntermediateGraph roomSize recursionDepth

-- Process:
-- 1. For every sub-graph - add an x/y offset based on its position in the matrix, as well as the side length
-- (side length can be calculated from roomSize and recursion depth).
-- 2. Merge the adjacency maps via Map.unions
-- 3. Add length-1 edges for transitions between "rooms" (or expanded rooms).
buildIntermediateGraph :: Int -> Int -> [[AdjacencyMap]] -> AdjacencyMap
buildIntermediateGraph roomSize recursionDepth graphss = mergedGraph
  where
    sideLength = calculateSideLength roomSize recursionDepth
    graphssWithOfssets = offsetGraphss sideLength graphss
    mergedGraph = mergeGraphss graphssWithOfssets

-- Offset graph ------------

offsetGraphss :: Integer -> [[AdjacencyMap]] -> [[AdjacencyMap]]
offsetGraphss sideLength graphss = matrixMap (uncurry offsetGraph) graphssWithOffsetss
  where
    indexMatrix = [[P2 x y | x <- [0 ..]] | y <- [0 ..]]
    offsetMatrix = matrixMap (`scaleBy` sideLength) indexMatrix
    graphssWithOffsetss = matrixZip graphss offsetMatrix

-- Moves both the source and target nodes by the offset.
offsetGraph :: AdjacencyMap -> Pos -> AdjacencyMap
offsetGraph graph offset = 
  Map.mapKeys (moveBy offset) $
  Map.map (Set.map (\(p, d) -> (p `moveBy` offset, d))) graph

-- Merge graphss ------------------------------------

mergeGraphss :: [[AdjacencyMap]] -> AdjacencyMap
mergeGraphss = Map.unions . concat

-- Reduce graph to only side nodes ----------------

reduceToSideNodes :: Int -> Int -> AdjacencyMap -> AdjacencyMap
reduceToSideNodes roomSize recursionDepth graph = Map.unionsWith (Set.union) $ 
  map (filterSideNodes totalSideLength . buildGraphForSideNode sideLength graph) sideNodes
  where
    sideLength = calculateSideLength roomSize recursionDepth
    totalSideLength = sideLength * toInteger roomSize
    sideNodes = filter (isSideNode totalSideLength) $ Map.keys graph

isSideNode :: Integer -> Pos -> Bool
isSideNode totalSideLength (P2 x y) =
  x == 0 ||
  y == 0 ||
  x == totalSideLength - 1 ||
  y == totalSideLength - 1

filterSideNodes :: Integer -> AdjacencyMap -> AdjacencyMap
filterSideNodes totalSideLength = Map.filterWithKey (\p _ -> isSideNode totalSideLength p)

-- Build the graph with only edges from one node to all the others, taking into account
-- room transitions with length 1.
-- Note: The returned map actually contains distances from the other nodes to the start node,
-- not the other way around. The other direction is handled by later iterations.

-- Remember: Handle room transitions with cost 1 in the adjacency function.
buildGraphForSideNode :: Integer -> AdjacencyMap -> Pos -> AdjacencyMap
buildGraphForSideNode sideLength graph node = Map.delete node $ Map.map (\(_, d) -> Set.singleton (node, d)) predMap
  where
    predMap = dijkstraFull adjacency node :: Map Pos ([Pos], Int)
    adjacency = mkRecursiveAdjacency sideLength graph

mkRecursiveAdjacency :: Integer -> AdjacencyMap -> Pos -> [(Pos, Int)]
mkRecursiveAdjacency sideLength graph node = neighborInOtherRoom ++ negihborsInsideRoom
  where
    negihborsInsideRoom = case Map.lookup node graph of
      Nothing -> []
      Just res -> Set.toList res
    neighborInOtherRoom = case findNeighborInOtherRoom sideLength graph node of
      Nothing -> []
      Just res -> [res]

findNeighborInOtherRoom :: Integer -> AdjacencyMap -> Pos -> Maybe (Pos, Int)
findNeighborInOtherRoom sideLength graph (P2 x y)
  | Map.member p graph = Just (p, 1)
  | otherwise = Nothing
  where
    x' = findNeighborCoord sideLength x
    y' = findNeighborCoord sideLength y
    p = P2 x' y'

findNeighborCoord :: Integer -> Integer -> Integer
findNeighborCoord sideLength coord
  | r == 0 = coord - 1
  | r == sideLength - 1 = coord + 1
  | otherwise = coord
  where
    r = coord `mod` sideLength

-- Utils

calculateSideLength :: Int -> Int -> Integer
calculateSideLength roomSize recursionDepth = (toInteger roomSize) ^ (toInteger recursionDepth)

matrixMap :: (a -> b) -> [[a]] -> [[b]]
matrixMap = map . map

matrixZip :: [[a]] -> [[b]] -> [[(a, b)]]
matrixZip as bs = map (uncurry zip) $ zip as bs