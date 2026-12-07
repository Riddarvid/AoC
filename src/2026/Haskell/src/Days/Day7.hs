module Days.Day7 (solve) where
import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point (moveBy, vectorBetween), Point2 (P2))
import           AoCUtils.Regex    (parseSignedInts)
import           Data.Char         (isUpper)
import           Data.List         (isSubsequenceOf)
import           Data.Map          (Map, (!))
import qualified Data.Map          as Map
import           Data.Maybe        (fromJust, listToMaybe, mapMaybe)
import           Data.Set          (Set)
import qualified Data.Set          as Set
import           Debug.Trace       (traceShow)

data Instruction = Instruction String InstructionType

data InstructionType = IExact Int Int | IRelative Int Int String | IBetween String String

data Deduction = DExact Int Int | DRelative Int Int String | DBetween String String | DLine String String
  deriving (Show)

type Pos = Point2 Int

-- The list of instructions is the list of possible ways to identify the name.
type DeductionMap = Map String [Deduction]

solve :: Solver
solve input = let
  deductionMap = parseInput input
  part1 = solve1 deductionMap
  part2 = solve2 deductionMap
  test = deductionMap ! "PCPGM"
  in (showCoord part1, show part2)

showCoord :: Pos -> String
showCoord (P2 x y) = show x ++ "," ++ show y

parseInput :: String -> DeductionMap
parseInput input =
  Map.fromListWith (++) $
  map (\(name, deduction) -> (name, [deduction])) $
  concatMap deductionsFromInstructions instructions
  where
    instructions = parseInstructions input

parseInstructions :: String -> [Instruction]
parseInstructions = map parseInstruction . lines

parseInstruction :: String -> Instruction
parseInstruction input = Instruction name1 instructionType
  where
    (name1, line') = span (/= ' ') input
    ints = parseSignedInts input
    int1 = ints !! 0
    int2 = ints !! 1
    instructionType
      | "at" `isSubsequenceOf` input = IExact int1 int2
      | "from" `isSubsequenceOf` input = IRelative int1 int2 name2
      | "between" `isSubsequenceOf` input = IBetween name2 name3
      | otherwise = error "No parse"
    (name2, line'') = span isUpper $ dropWhile (not . isUpper) line'
    name3 = takeWhile isUpper $ dropWhile (not . isUpper) line''

deductionsFromInstructions :: Instruction -> [(String, Deduction)]
deductionsFromInstructions (Instruction name instructionType) = case instructionType of
  IExact x y             -> deductionsExact name x y
  IRelative x y other    -> deductionsRelative name x y other
  IBetween other1 other2 -> deductionsBetween name other1 other2

deductionsExact :: String -> Int -> Int -> [(String, Deduction)]
deductionsExact name x y = [(name, DExact x y)]

deductionsRelative :: String -> Int -> Int -> String -> [(String, Deduction)]
deductionsRelative name x y other = [
  (name, DRelative x y other),
  (other, DRelative (-x) (-y) name)
  ]

deductionsBetween :: String -> String -> String -> [(String, Deduction)]
deductionsBetween middle other1 other2 = [
  (middle, DBetween other1 other2),
  (other1, DLine other2 middle),
  (other2, DLine other1 middle)
  ]

solve1 :: DeductionMap -> Pos
solve1 = fromJust . flip positionOf "SHOVEL"

-- We actually have multiple ways of deciding locations, we don't have to go only by the first name.
-- An absolute instruction still only tells us the exact location of one thing.
-- A relative instruction can use one of the names to decide the other
-- A between instruction can use two of the names to decide the third
-- Absolute and relative are pretty straight-forward. An absolut instruction is unchanged.
-- When parsing a relative instruction, we can just add both directions as relative instructions.
-- For Between, we need a new type to express that the "missing" name is at the end of the line.
-- With that, we should be able to solve it the same way as we just did, there will just be a few alternatives for
-- deciding an instruction.
solve2 :: DeductionMap -> Pos
solve2 = fromJust . flip positionOf "X"

-- For every name, we will attempt all possible ways of deducing its value until it's either found, or we have
-- run out of deductions. In order to avoid cycles, we keep track of the undecided elements that we have already
-- encountered in this "chain".
positionOf :: DeductionMap -> String -> Maybe Pos
positionOf deductionMap = go Set.empty
  where
    go :: Set String -> String -> Maybe Pos
    go inChain name
      -- | traceShow name False = undefined
      | Set.member name inChain = Nothing
      | otherwise = traceShow name $ case Map.lookup name deductionMap of
      Nothing         -> error "Name does not exist"
      Just deductions -> let
        inChain' = Set.insert name inChain
        in listToMaybe $ mapMaybe (deduce inChain') deductions
    deduce :: Set String -> Deduction -> Maybe Pos
    deduce inChain deduction = case deduction of
      DExact x y             -> return (P2 x y)
      DRelative dx dy other  -> do
        P2 x y <- go inChain other
        return (P2 (x + dx) (y + dy))
      DBetween other1 other2 -> do
        p1 <- go inChain other1
        p2 <- go inChain other2
        return $ between p1 p2
      DLine other1 other2 -> do
        p1 <- go inChain other1
        p2 <- go inChain other2
        return $ line p1 p2

between :: Pos -> Pos -> Pos
between (P2 x1 y1) (P2 x2 y2) = P2 x y
  where
    x = (x1 + x2) `div` 2
    y = (y1 + y2) `div` 2

line :: Pos -> Pos -> Pos
line p1 p2 = p2 `moveBy` v
  where
    v = vectorBetween p1 p2

-----------------------

deduceIteration :: Map String Pos -> [(String, [Deduction])] -> Map String Pos
deduceIteration = foldr deduce'

deduce' :: (String, [Deduction]) -> Map String Pos -> Map String Pos
deduce' (name, deductions) known = undefined
