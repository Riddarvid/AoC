{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Days.Day9 (solve) where
import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point (moveBy), Point2 (P2), findDimensions)
import           AoCUtils.Matrices (matrixToMapList)
import           Data.Foldable     (find)
import           Data.Map          (Map, (!))
import qualified Data.Map          as Map
import           Data.Maybe        (catMaybes, fromJust, mapMaybe)
import           Data.Set          (Set)
import qualified Data.Set          as Set

data Tile = Obstruction | Unknown | Vertical | Horizontal | DownRight | DownLeft | UpRight | UpLeft
  deriving (Eq)

instance Show Tile where
  show :: Tile -> String
  show = (: []) . showTile'

type Pos = Point2 Int

type TileMap = Map Pos Tile

data Direction = DUp | DRight | DDown | DLeft
  deriving (Eq, Show)

solve :: Solver
solve input = let
  tileMap = parseTileMap input
  part1 = solve1 tileMap
  part2 = solve2 tileMap
  in (show part1, show part2)

parseTileMap :: String -> TileMap
parseTileMap input = Map.map parseTile $ Map.fromList charMapList
  where
    (charMapList, _, _) = matrixToMapList $ lines input

parseTile :: Char -> Tile
parseTile c = case c of
  '#' -> Obstruction
  '.' -> Unknown
  '|' -> Vertical
  '-' -> Horizontal
  'F' -> DownRight
  '7' -> DownLeft
  'L' -> UpRight
  'J' -> UpLeft
  _   -> error ("Failed to parse tile: " ++ show c)

-- Solution -------------------------------

solve1 :: TileMap -> Integer
solve1 tileMap = calculateScore fullTileMap
  where
    fullTileMap = fromJust $ inferAsFarAsPossible tileMap

calculateScore :: TileMap -> Integer
calculateScore = sum . Map.mapWithKey calculateTileScore

calculateTileScore :: Pos -> Tile -> Integer
calculateTileScore p tile = baseTime * positionFactor
  where
    baseTime = getBaseTime tile
    positionFactor = getPositionFactor p

getBaseTime :: Tile -> Integer
getBaseTime tile = case tile of
  Obstruction -> 0
  Unknown     -> 0
  Vertical    -> 2
  Horizontal  -> 3
  DownRight   -> 5
  DownLeft    -> 7
  UpRight     -> 11
  UpLeft      -> 13

getPositionFactor :: Pos -> Integer
getPositionFactor (P2 x y) = 1 + toInteger y + (1000 * toInteger x)

inferAsFarAsPossible :: TileMap -> Maybe TileMap
inferAsFarAsPossible tileMap = do
  inferred <- infer tileMap
  if null inferred
    then return tileMap
    else do
      let tileMap' = foldr (uncurry Map.insert) tileMap inferred
      inferAsFarAsPossible tileMap'

infer :: TileMap -> Maybe [(Pos, Tile)]
infer tileMap = fmap catMaybes $ mapM (inferTile tileMap) $ Map.keys $ Map.filter (== Unknown) tileMap

-- Since all tiles have exactly two connections, we can perform inference in two cases:
-- 1. Two of our neighbors are connections facing us -> the shape must go between these
-- 2. Two of our neighbors are obstructions, out of bounds, or are non connecting traces
-- -> shape must go between the other two neighbors
-- The outer maybe signifies whether we got an illegal state.
-- The inner one signifies whether any inference was possible.
inferTile :: TileMap -> Pos -> Maybe (Maybe (Pos, Tile))
inferTile tileMap pos = case tilesFacingUs of
  [d1, d2] -> Just $ Just (pos, directionsToTile d1 d2)
  ds -> if length ds > 2
    then Nothing
    else case tilesNotFacingUs of
      [d1, d2] -> let
        (d1', d2') = otherDirections d1 d2
        in Just $ Just (pos, directionsToTile d1' d2')
      ds' -> if length ds' > 2
        then Nothing
        else Just Nothing
  where
    tilesFacingUs = getTilesFacingUs pos tileMap
    tilesNotFacingUs = getTilesFacingAway pos tileMap

getTilesFacingUs :: Pos -> TileMap -> [Direction]
getTilesFacingUs p tileMap = filter (facesUs p tileMap) allDirections

facesUs :: Pos -> TileMap -> Direction -> Bool
facesUs p tileMap direction = case Map.lookup other tileMap of
  Nothing   -> False
  Just tile -> case tileToDirections tile of
    Nothing       -> False
    Just (d1, d2) -> any (== oppositeDir direction) [d1, d2]
  where
    other = p `moveBy` (directionToVector direction)

getTilesFacingAway :: Pos -> TileMap -> [Direction]
getTilesFacingAway p tileMap = filter (facesAway p tileMap) allDirections

facesAway :: Pos -> TileMap -> Direction -> Bool
facesAway p tileMap direction = case Map.lookup other tileMap of
  Nothing   -> True
  Just tile -> case tileToDirections tile of
    Nothing       -> tile == Obstruction
    Just (d1, d2) -> all (/= oppositeDir direction) [d1, d2]
  where
    other = p `moveBy` (directionToVector direction)

otherDirections :: Direction -> Direction -> (Direction, Direction)
otherDirections d1 d2 = case filter (\d -> d /= d1 && d /= d2) allDirections of
  [d1', d2'] -> (d1', d2')
  _          -> error "Illegal direction combination"

allDirections :: [Direction]
allDirections = [DUp, DRight, DDown, DLeft]

allKnownTiles :: [Tile]
allKnownTiles = [Vertical, Horizontal, DownRight, DownLeft, UpRight, UpLeft]

tileToDirections :: Tile -> Maybe (Direction, Direction)
tileToDirections tile = case tile of
  Obstruction -> Nothing
  Unknown     -> Nothing
  Vertical    -> Just (DUp, DDown)
  Horizontal  -> Just (DRight, DLeft)
  DownRight   -> Just (DDown, DRight)
  DownLeft    -> Just (DDown, DLeft)
  UpRight     -> Just (DUp, DRight)
  UpLeft      -> Just (DUp, DLeft)

directionsToTile :: Direction -> Direction -> Tile
directionsToTile direction1 direction2 = case (direction1, direction2) of
  (DDown, DUp)    -> Vertical
  (DUp, DDown)    -> Vertical
  (DLeft, DRight) -> Horizontal
  (DRight, DLeft) -> Horizontal
  (DDown, DRight) -> DownRight
  (DRight, DDown) -> DownRight
  (DDown, DLeft)  -> DownLeft
  (DLeft, DDown)  -> DownLeft
  (DUp, DRight)   -> UpRight
  (DRight, DUp)   -> UpRight
  (DUp, DLeft)    -> UpLeft
  (DLeft, DUp)    -> UpLeft
  _               -> error "Illegal direction combination"

directionToVector :: Direction -> Pos
directionToVector direction = case direction of
  DUp    -> P2 0 (-1)
  DRight -> P2 1 0
  DDown  -> P2 0 1
  DLeft  -> P2 (-1) 0

oppositeDir :: Direction -> Direction
oppositeDir direction = case direction of
  DUp    -> DDown
  DRight -> DLeft
  DDown  -> DUp
  DLeft  -> DRight

-- Part 2 ----

-- For part 2, I think something like a backtracking "sudoku solver" is a reasonable approach, i.e.
-- we pick some unknown point, and basically do a DFS search. I think we can perform inference after placing the tile
-- as well, in order to speed up the process. We should of course also check that the tile placement was valid at all.
-- We also need to properly handle the cases where inference is not possible, due to invalid constructions.
-- I think that would be if a tile ever had more than two incoming connections, or more than two blocking neighbors.

solve2 :: TileMap -> Integer
solve2 tileMap = calculateScore tileMap'
  where
    tileMap' = inferFully (fromJust $ inferAsFarAsPossible tileMap)

inferFully :: TileMap -> TileMap
inferFully tileMap = head $ inferFully' tileMap

-- Currently, I check the condition of being one complete circuit only at the end. Things can probably
-- be sped up by verifying this throughout the process.
inferFully' :: TileMap -> [TileMap]
inferFully' tileMap = case find (\(_, t) -> t == Unknown) $ Map.toList tileMap of
  Nothing     -> if isSingleCircuit tileMap then [tileMap] else []
  Just (p, _) -> if hasClosedCircuit tileMap then [] else let
    candidates = mapMaybe (tryInsertTile p tileMap) allKnownTiles
    candidates' = mapMaybe inferAsFarAsPossible candidates
    in concatMap inferFully' candidates'

-- Inserts the tile if it is legal to do so, i.e. we are not blocked and do not block our neighbors.
tryInsertTile :: Pos -> TileMap -> Tile -> Maybe TileMap
tryInsertTile p tileMap tile
  | not weAreBlocked && not weBlock = Just $ Map.insert p tile tileMap
  | otherwise = Nothing
  where
    (d1, d2) = fromJust $ tileToDirections tile
    (other1, other2) = otherDirections d1 d2
    facingUs = getTilesFacingUs p tileMap
    facingAway = getTilesFacingAway p tileMap
    weAreBlocked = elem d1 facingAway || elem d2 facingAway
    weBlock = elem other1 facingUs || elem other2 facingUs

isSingleCircuit :: TileMap -> Bool
isSingleCircuit tileMap = case find (const True) $ Map.toList circuitMap of
  Nothing     -> error "Map has no unobstructed tiles"
  Just (startPoint, _) -> let
    (circuit, closed) = exploreCircuit startPoint tileMap False
    in if closed then Set.size circuit == Map.size circuitMap else False
  where
    circuitMap = Map.filter (/= Obstruction) tileMap

-- Returns the set of explored positions. The boolean signifies whether the circuit was closed or not.
-- There is probably a more efficient solution using something like disjoint sets here.
exploreCircuit :: Pos -> TileMap -> Bool -> (Set Pos, Bool)
exploreCircuit startPos tileMap exploreBothDirectionsIfNotClosed
  | closed = (explored1, closed)
  | exploreBothDirectionsIfNotClosed = (Set.union explored1 explored2, False)
  | otherwise = (explored1, False)
  where
    tile = tileMap ! startPos
    (dir1, dir2) = fromJust $ tileToDirections tile
    next1 = startPos `moveBy` (directionToVector dir1)
    next2 = startPos `moveBy` (directionToVector dir2)
    (explored1, closed) = findClosedCircuit' startPos tileMap next1 dir1
    (explored2, _) = findClosedCircuit' startPos tileMap next2 dir2

-- Walks until we are back at the start
findClosedCircuit' :: Pos -> TileMap -> Pos -> Direction -> (Set Pos, Bool)
findClosedCircuit' startPos tileMap = go (Set.singleton startPos)
  where
    go :: Set Pos -> Pos -> Direction -> (Set Pos, Bool)
    go circuit current dir
      | current == startPos = (circuit, True)
      | otherwise = case tileToDirections tile of
        Just (d1, d2) -> let
          nextDir = if oppositeDir dir == d1 then d2 else d1
          next = current `moveBy` (directionToVector nextDir)
          in go (Set.insert current circuit) next nextDir
        Nothing -> (circuit, False)
      where
        tile = tileMap ! current

hasClosedCircuit :: TileMap -> Bool
hasClosedCircuit tileMap = hasClosedCircuit' tileMap toExplore
  where
    toExplore = Map.keysSet $ Map.filter (\t -> t /= Obstruction && t /= Unknown) tileMap

hasClosedCircuit' :: TileMap -> Set Pos -> Bool
hasClosedCircuit' tileMap toExplore = case find (const True) toExplore of
  Nothing -> False
  Just p -> let
    (circuit, closed) = exploreCircuit p tileMap True
    in if closed then True else hasClosedCircuit' tileMap $ Set.difference toExplore circuit

-- Debug ----

showTileMap :: TileMap -> String
showTileMap tileMap = unlines $ map (showTileRow tileMap minX maxX) [minY .. maxY]
  where
    (minX, minY, maxX, maxY) = findDimensions $ Map.keysSet tileMap

showTileRow :: TileMap -> Int -> Int -> Int -> String
showTileRow tileMap minX maxX y = map (\x -> showTile tileMap x y) [minX .. maxX]

showTile :: TileMap -> Int -> Int -> Char
showTile tileMap x y = case Map.lookup (P2 x y) tileMap of
  Nothing   -> '?'
  Just tile -> showTile' tile

showTile' :: Tile -> Char
showTile' tile = case tile of
  Obstruction -> '#'
  Unknown     -> '.'
  Vertical    -> '|'
  Horizontal  -> '-'
  DownRight   -> 'F'
  DownLeft    -> '7'
  UpRight     -> 'L'
  UpLeft      -> 'J'
