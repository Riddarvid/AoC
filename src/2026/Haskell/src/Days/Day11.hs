module Days.Day11 (solve) where
import AoCUtils.Days (Solver)
import AoCUtils.Regex (parseSignedInts)
import Data.Maybe (catMaybes)
import Data.List (sortBy)
import Data.Ord (comparing)

data Instruction = Instruction Operation (Maybe Condition)
  deriving Show

data Operation = Add Integer | Sub Integer
  deriving Show

data Condition = CLT Integer | CGT Integer
  deriving Show

solve :: Solver
solve input = let
  instructions = map parseInstruction $ lines input
  part1 = solve1 instructions
  part2 = solve2 instructions
  in (show part1, show part2)

parseInstruction :: String -> Instruction
parseInstruction input = Instruction operation condition
  where
    operation = parseOperation input ints
    condition = parseCondition input ints
    ints = parseSignedInts input

parseOperation :: String -> [Integer] -> Operation
parseOperation input ints
  | input !! 6 == 'a' = Add value
  | otherwise = Sub value
  where
    value = ints !! 0

parseCondition :: String -> [Integer] -> Maybe Condition
parseCondition input ints
  | '<' `elem` input = Just $ CLT value
  | '>' `elem` input = Just $ CGT value
  | otherwise = Nothing
  where
    value = ints !! 1

solve1 :: [Instruction] -> Integer
solve1 = foldl applyInstruction 2026

applyInstruction :: Integer -> Instruction -> Integer
applyInstruction acc (Instruction operation condition)
  | conditionApplies condition acc = applyOperation operation acc
  | otherwise = acc

conditionApplies :: Maybe Condition -> Integer -> Bool
conditionApplies maybeCondition acc = case maybeCondition of
  Nothing -> True
  Just condition -> case condition of
    CLT value -> acc < value
    CGT value -> acc > value

applyOperation :: Operation -> Integer -> Integer
applyOperation operation acc = case operation of
  Add value -> value + acc
  Sub value -> value - acc

-- From empirical evidence, it looks like we have a lot of consecutive numbers.
-- Because of this, ranges can be used to gain a lot of optimization.

solve2 :: [Instruction] -> Integer
solve2 = sum . map nNumbersInRange . foldr findPredecessorsMultiple ([singletonRange 2026])

-- The first must be smaller than the second.
-- (a, b) represents [a .. b], i.e. inclusive
type Range = (Integer, Integer)

nNumbersInRange :: Range -> Integer
nNumbersInRange (start, end) = end - start + 1

singletonRange :: Integer -> Range
singletonRange n = (n, n)

-- The list should always be sorted, and overlapping ranges should be merged.
findPredecessorsMultiple :: Instruction -> [Range] -> [Range]
findPredecessorsMultiple instruction ranges = 
  mergeRanges $ sortBy (comparing fst) $ concatMap (findPredecessors instruction) ranges

-- Input must be sorted by start
mergeRanges :: [Range] -> [Range]
mergeRanges ranges = case ranges of
  (r1 : r2 : rs) -> case tryMerge r1 r2 of
    Nothing -> r1 : mergeRanges (r2 : rs)
    Just r -> mergeRanges (r : rs)
  _ -> ranges

tryMerge :: Range -> Range -> Maybe Range
tryMerge (low1, high1) (low2, high2)
  | high1 >= low2 - 1 = Just (low1, (max high1 high2))
  | otherwise = Nothing

-- The first return value are the values for which the condition hold,
-- The second is the values for which it doesn't.
partitionRange :: Maybe Condition -> Range -> (Maybe Range, Maybe Range)
partitionRange maybeCond range = case maybeCond of
  Nothing -> (Just range, Nothing)
  Just cond -> partitionRange' cond range

partitionRange' :: Condition -> Range -> (Maybe Range, Maybe Range)
partitionRange' cond range@(low, high) = case cond of
  CLT value -> if value < low
    then (Nothing, Just range)
    else if value > high 
      then (Just range, Nothing)
      else (Just (low, value - 1), Just (value, high))
  CGT value -> if value > high
    then (Nothing, Just range)
    else if value < low 
      then (Just range, Nothing)
      else (Just (value + 1, high), Just (low, value))

findPredecessors :: Instruction -> Range -> [Range]
findPredecessors instruction range = catMaybes [
  findPredecessorWhenCondApplies instruction range,
  findPredecessorWhenCondDoesNotApply instruction range
  ]

reverseOperationRange :: Operation -> Range -> Range
reverseOperationRange operation (low, high) = (min v1 v2, max v1 v2)
  where
    v1 = reverseOperation operation low
    v2 = reverseOperation operation high

reverseOperation :: Operation -> Integer -> Integer
reverseOperation operation acc = case operation of
  Add value -> acc - value
  Sub value -> value - acc

findPredecessorWhenCondApplies :: Instruction -> Range -> Maybe Range
findPredecessorWhenCondApplies (Instruction operation maybeCond) range = previousRange'
  where
    previousRange = reverseOperationRange operation range
    (previousRange', _) = partitionRange maybeCond previousRange

findPredecessorWhenCondDoesNotApply :: Instruction -> Range -> Maybe Range
findPredecessorWhenCondDoesNotApply (Instruction _ maybeCond) range = previousRange
  where
    (_, previousRange) = partitionRange maybeCond range