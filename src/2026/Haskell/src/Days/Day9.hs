{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
{-# LANGUAGE InstanceSigs #-}
module Days.Day9 (solve) where
import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point (moveBy), Point2 (P2), findDimensions)
import           AoCUtils.Matrices (matrixToMapList)
import           Data.Foldable     (find)
import           Data.Map          (Map)
import qualified Data.Map          as Map
import           Data.Maybe        (catMaybes, fromJust, mapMaybe)
import           Debug.Trace       (trace, traceShow, traceShowId)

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
solve2 tileMap = trace (showTileMap tileMap') calculateScore tileMap'
  where
    tileMap' = inferFully (fromJust $ inferAsFarAsPossible tileMap)

inferFully :: TileMap -> TileMap
inferFully tileMap = head $ inferFully' tileMap

inferFully' :: TileMap -> [TileMap]
inferFully' tileMap = case find (\(_, t) -> t == Unknown) $ Map.toList tileMap of
  Nothing     -> [tileMap]
  Just (p, _) -> let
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
