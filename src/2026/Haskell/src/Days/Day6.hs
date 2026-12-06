{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
module Days.Day6 (solve) where
import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point (moveBy, vectorBetween),
                                    Point2 (P2, p2X))
import           AoCUtils.Regex    (parseUnsignedInts)
import           Data.List         (find, intersect, (\\))
import           Data.Map          (Map, (!))
import qualified Data.Map          as Map
import           Data.Maybe        (fromJust, mapMaybe)

-- Idea: We know that the corner lights are the only ones only connected to two other lights.
-- If we start by a corner and follow one of the edges, we can then basically go row by row
-- and complete the "puzzle". Note that row and column are indistinguishable here, so we'll just pick
-- one of the directions.

-- Step one is to create a map that contains both the directions.

type ConnectionMap a = Map a [a]
type PosMap a = Map Pos a

type Pos = Point2 Int

solve :: Solver
solve input = let
  oneDirectionalLightMap = parseInput input
  lightMap = makeBiDirectional oneDirectionalLightMap
  posMap = untangle lightMap
  part1 = solve1 posMap
  part2 = solve2 posMap
  in (show part1, showCoord part2)

showCoord :: Pos -> String
showCoord (P2 x y) = show x ++ "," ++ show y

-- Parsing ----------------------

parseInput :: String -> ConnectionMap Int
parseInput = Map.fromList . map parseLine . lines

parseLine :: String -> (Int, [Int])
parseLine line = case ints of
  (main : connections) -> (main, connections)
  _                    -> error "Invalid line"
  where
    ints = parseUnsignedInts line

-- Preparation -------------------

makeBiDirectional :: Ord a => ConnectionMap a -> ConnectionMap a
makeBiDirectional = Map.foldrWithKey handleEntry Map.empty

handleEntry :: Ord a => a -> [a] -> ConnectionMap a -> ConnectionMap a
handleEntry main connected lightMap = foldr (addBiDirectionalConnection main) lightMap connected

addBiDirectionalConnection :: Ord a => a -> a -> ConnectionMap a -> ConnectionMap a
addBiDirectionalConnection light1 light2 lightMap =
  addConnection light2 light1 $
  addConnection light1 light2 lightMap

addConnection :: Ord a => a -> a -> ConnectionMap a -> ConnectionMap a
addConnection light1 light2 = Map.insertWith (++) light1 [light2]

-- technically imprecise, but should be fine at such a small size
getMapSide :: Map a b -> Int
getMapSide = (round :: Double -> Int) . sqrt . fromIntegral . Map.size

------ Untangling --------------

-- Given a connection map, instead builds a map from position to light ID of that position.
untangle :: (Ord a) => ConnectionMap a -> PosMap a
untangle connectionMap = foldl (buildRow connectionMap) mapWithFirstRow [1 .. (side - 1)]
  where
    mapWithFirstRow = buildFirstRow connectionMap
    side = getMapSide connectionMap

buildFirstRow :: (Ord a) => ConnectionMap a -> PosMap a
buildFirstRow connectionMap = foldl (buildRowEntryFirstRow connectionMap) startMap [1 .. (side - 1)]
  where
    corners = Map.toList $ Map.filter (\xs -> length xs == 2) connectionMap
    startCorner = head corners
    side = getMapSide connectionMap
    startMap = Map.singleton (P2 0 0) $ fst startCorner

-- Requirements for next light:
-- 1. Must not be on index - 2
-- 2. Must be a side/corner tile
buildRowEntryFirstRow :: (Ord a) => ConnectionMap a -> PosMap a -> Int -> PosMap a
buildRowEntryFirstRow connectionMap posMap index =
  (Map.insert (P2 index 0) nextLight posMap)
  where
    lastLight = posMap ! (P2 (index - 1) 0)
    candidates = connectionMap ! lastLight
    candidates' = case Map.lookup (P2 (index - 2) 0) posMap of
      Just lastLastLight -> filter (/= lastLastLight) candidates
      Nothing            -> candidates
    candidates'' = filter (isSideOrCorner connectionMap) candidates'
    nextLight = head candidates''

isSideOrCorner :: Ord a => ConnectionMap a -> a -> Bool
isSideOrCorner connectionMap light = length (connectionMap ! light) < 4

-- Assumes that the row with index (rowIndex - 1) has already been built intoPosMap
buildRow :: Ord a => ConnectionMap a -> PosMap a -> Int -> PosMap a
buildRow connectionMap posMap rowIndex = foldl (buildRowEntry rowIndex connectionMap) startMap [1 .. (side - 1)]
  where
    above = posMap ! (P2 0 (rowIndex - 1))
    candidates = connectionMap ! above
    existing = mapMaybe (`Map.lookup` posMap) [(P2 0 (rowIndex - 2)), (P2 1 (rowIndex - 1))]
    startLight = case candidates \\ existing of
      [x] -> x
      _   -> error "Invalid candidate list"
    startMap = Map.insert (P2 0 rowIndex) startLight posMap
    side = getMapSide connectionMap

-- Requirements for next light:
-- 1. Must be neighbor of element to the left and to the top
-- 2. Must not be in posMap already
buildRowEntry :: (Ord a) => Int -> ConnectionMap a -> PosMap a -> Int -> PosMap a
buildRowEntry rowIndex connectionMap posMap colIndex = Map.insert (P2 colIndex rowIndex) nextLight posMap
  where
    leftLight = posMap ! (P2 (colIndex - 1) rowIndex)
    leftNeighbors = connectionMap ! leftLight
    topLight = posMap ! (P2 colIndex (rowIndex - 1))
    topNeighbors = connectionMap ! topLight
    candidates = intersect leftNeighbors topNeighbors
    topLeftLight = posMap ! (P2 (colIndex - 1) (rowIndex - 1))
    nextLight = case filter (/= topLeftLight) candidates of
      [x] -> x
      _   -> error "Too many or few candidates"

-- Part 1 ---------------------

solve1 :: PosMap Int -> Int
solve1 posMap = case Map.lookup (P2 centerIndex centerIndex) posMap of
  Just res -> res
  Nothing  -> error "Center element not found"
  where
    side = getMapSide posMap
    centerIndex = side `div` 2 -- we know that side must be odd for there to be a center

-- Part 2 ----------------------


solve2 :: PosMap Int -> Pos
solve2 posMap = fromJust $ posForId 2026 $ Map.toList posMapTransformed
  where
    posList = Map.toList posMap
    p1 = fromJust $ posForId 1 posList
    p2 = fromJust $ posForId 2 posList
    p3 = fromJust $ posForId 3 posList
    requirements = [(p1, P2 47 30), (p2, P2 29 59), (p3, P2 56 35)]
    side = getMapSide posMap
    center = P2 (side `div` 2) (side `div` 2)
    transformation = fromJust $ findTransformation requirements center
    posMapTransformed = Map.mapKeys transformation posMap

posForId :: Eq a => a -> [(Pos, a)] -> Maybe Pos
posForId x = fmap fst . find (\(_, y) -> x == y)

findTransformation :: [(Pos, Pos)] -> Pos -> Maybe Transformation
findTransformation requirements center = do
  transformation <- find (matchesRequirements requirements) (gridTransformations center)
  let translation = requiredTranslation p1 p1Target transformation
  return (translation . transformation)
  where
    (p1, p1Target) = head requirements

matchesRequirements :: [(Pos, Pos)] -> Transformation -> Bool
matchesRequirements requirements transformation = all (\(a, b) -> transformation' a == b) requirements
  where
    (p1, p1Target) = head requirements
    translation = requiredTranslation p1 p1Target transformation
    transformation' = translation . transformation

requiredTranslation :: Pos -> Pos -> Transformation -> Transformation
requiredTranslation p pTarget transformation = translation
  where
    pTransformed = transformation p
    translation = (`moveBy` (vectorBetween pTransformed pTarget))

type Transformation = Pos -> Pos

gridTransformations :: Pos -> [Transformation]
gridTransformations center = [f . r | f <- flips (p2X center), r <- rotations center]

-- Flips

flips :: Int -> [Transformation]
flips flipCenter = take 2 $ iterate (. flipAlongVerticalLine flipCenter) id

flipAlongVerticalLine :: Int -> Transformation
flipAlongVerticalLine flipX =
  translate (P2 flipX 0) .
  flipAlongYAxis .
  translate (P2 (-flipX) 0)

flipAlongYAxis :: Transformation
flipAlongYAxis (P2 x y) = P2 (-x) y

-- Rotations

rotations :: Pos -> [Transformation]
rotations rotationCenter = take 4 $ iterate (. rotate90DegreesAroundPoint rotationCenter) id

rotate90DegreesAroundPoint :: Pos -> Transformation
rotate90DegreesAroundPoint center@(P2 x y) =
  translate center .
  rotate90DegreesAroundOrigo .
  translate (P2 (-x) (-y))

translate :: Pos -> Transformation
translate v = (`moveBy` v)

rotate90DegreesAroundOrigo :: Transformation
rotate90DegreesAroundOrigo (P2 vx vy) = P2 (-vy) vx
