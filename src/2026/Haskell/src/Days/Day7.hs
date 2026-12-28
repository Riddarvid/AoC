{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Days.Day7 (solve) where
import           AoCUtils.Days     (Solver)
import           AoCUtils.Geometry (Point2 (P2), Point (scaleBy, moveBy))
import           Data.List         (sort, isSubsequenceOf, find, nub, groupBy)
import AoCUtils.Regex (parseSignedInts)
import Data.Char (isUpper)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.List.NonEmpty (NonEmpty, (<|))
import qualified Data.List.NonEmpty as NE
import Data.Function (on)

type Pos = Point2 Rational

-- An equation consists of a name on the left-hand side and the expression it is equal to
-- on the right-hand side.
data Equation a = Equation String (Expression a)
  deriving (Eq, Ord)

eName :: Equation a -> String
eName (Equation name _) = name

eExpr :: Equation a -> Expression a
eExpr (Equation _ expr) = expr

type PEquation = Equation Rational

instance (Show a) => Show (Equation a) where
  show :: Equation a -> String
  show = showEquation

showEquation :: Show a => Equation a -> String
showEquation (Equation name expr) = name ++ " = " ++ show expr

-- Expressions evaluate to Pos/Vector.
data Expression a = 
  Const (Point2 a) | 
  Variable String | 
  MoveBy (Expression a) (Expression a) |
  ScaleBy (Expression a) a | 
  Invert (Expression a)
  deriving (Eq, Ord)

type PExpression = Expression Rational

instance (Show a) => Show (Expression a) where
  show :: Expression a -> String
  show = showExpression

showExpression :: Show a => Expression a -> String
showExpression expr = case expr of
  Const p -> show p
  Variable var -> var
  MoveBy p v -> "(" ++ show p ++ " move by " ++ show v ++ ")"
  ScaleBy v scalar -> "(" ++ show scalar ++ " * " ++ show v ++ ")"
  Invert v -> "-" ++ show v

sortExpression :: Ord a => Expression a -> Expression a
sortExpression expr = case expr of
  Const _ -> expr
  Variable _ -> expr
  MoveBy e1 e2 -> let
    e1' = sortExpression e1
    e2' = sortExpression e2
    in MoveBy (min e1' e2') (max e1' e2')
  ScaleBy e s -> ScaleBy (sortExpression e) s
  Invert e -> Invert (sortExpression e)

sortEquation :: Ord a => Equation a -> Equation a
sortEquation (Equation name expr) = Equation name $ sortExpression expr

solve :: Solver
solve input = let
  equations = parseInput input
  equationsSorted = sort equations
  startState = RS Map.empty [] equationsSorted
  lastState@(RS _ _ equations') = NE.last $ iterateUntilNoChange substituteKnownAndExtractNewKnown startState
  in (show lastState, "")

parseInput :: String -> [PEquation]
parseInput = concatMap parseLine . lines

parseLine :: String -> [PEquation]
parseLine input
  | "at" `isSubsequenceOf` input = mkExacts name1 p
  | "from" `isSubsequenceOf` input = mkRelatives name1 name2 p
  | "between" `isSubsequenceOf` input = mkBetweens name1 name2 name3
  | otherwise = error "No parse"
  where
    (name1, line') = span (/= ' ') input
    ints = parseSignedInts input :: [Int]
    int1 = ints !! 0
    int2 = ints !! 1
    p = P2 (fromIntegral int1) (fromIntegral int2)
    (name2, line'') = span isUpper $ dropWhile (not . isUpper) line'
    name3 = takeWhile isUpper $ dropWhile (not . isUpper) line''

mkExacts :: String -> Pos -> [PEquation]
mkExacts a pos = [Equation a (Const pos)]

mkRelatives :: String -> String -> Pos -> [PEquation]
mkRelatives a b v = [
  Equation a (MoveBy (Variable b) (Const v)),
  Equation b (MoveBy (Variable a) (Invert (Const v)))
  ]

mkBetweens :: String -> String -> String -> [PEquation]
mkBetweens a b c = [
  Equation a (ScaleBy (MoveBy (Variable b) (Variable c)) (1 / 2)),
  Equation b (MoveBy (ScaleBy (Variable a) 2) (Invert (Variable c))),
  Equation c (MoveBy (ScaleBy (Variable a) 2) (Invert (Variable b)))
  ]

--------------------------------------

data ReductionState = RS (Map String Pos) [(String, String)] [PEquation]
  deriving (Eq)

instance Show ReductionState where
  show :: ReductionState -> String
  show (RS known substitutions equations) = 
    "\nRemaining equations:\n\n" ++ (unlines $ map show equations) ++ 
    "\n\nKnown: " ++ show nKnown ++
    "\nSubstitutions: " ++ show nSubstituted ++
    "\n\n Total known or substituted: " ++ show (nKnown + nSubstituted)
    where
      nKnown = Map.size known
      nSubstituted = length substitutions

substituteKnownAndExtractNewKnown :: ReductionState -> ReductionState
substituteKnownAndExtractNewKnown (RS knownVars substitutions equations) = RS knownVars' substitutions' equations'''
  where
    equations' = substituteKnowns knownVars equations
    newKnownList = mapMaybe evalNullaryEquation equations'
    (constants, pureSubstitutions) = findDiffss equations'
    pureSubstitutions' = nub pureSubstitutions
    newKnownList' = newKnownList ++ constants
    newKnownSet = Set.fromList $ map fst newKnownList'
    knownVars' = foldr (uncurry Map.insert) knownVars newKnownList'
    equations'' = filter (\(Equation name _) -> not $ Set.member name newKnownSet) equations'
    substitutions' = pureSubstitutions' ++ substitutions
    equations''' = nub $ sort $ map sortEquation $ performSubstitutions pureSubstitutions' equations''

performSubstitutions :: [(String, String)] -> [PEquation] -> [PEquation]
performSubstitutions substitutions = map (performSubstitutions' substitutions)

performSubstitutions' :: [(String, String)] -> PEquation -> PEquation
performSubstitutions' substitutions equation = foldr (uncurry performSubstitution) equation substitutions

performSubstitution :: String -> String -> PEquation -> PEquation
performSubstitution toSubstitute substitution (Equation name expr) = Equation name' expr'
  where
    name' = if name == toSubstitute then substitution else name
    expr' = performSubstitution' toSubstitute substitution expr

performSubstitution' :: String -> String -> PExpression -> PExpression
performSubstitution' toSubstitute substitution = go
  where
    go :: PExpression -> PExpression
    go expr = case expr of
      Const _ -> expr
      Variable var -> if var == toSubstitute then Variable substitution else expr
      MoveBy e1 e2 -> MoveBy (go e1) (go e2)
      ScaleBy e s -> ScaleBy (go e) s
      Invert e -> Invert (go e)

substituteKnowns :: (Map String Pos) -> [PEquation] -> [PEquation]
substituteKnowns knownVars equations = map (substituteKnown (`Map.lookup` knownVars)) equations

substituteKnown :: (String -> Maybe Pos) -> PEquation -> PEquation
substituteKnown lookupVar (Equation name expr) = Equation name $ substituteKnownExpression lookupVar expr

substituteKnownExpression :: (String -> Maybe Pos) -> PExpression -> PExpression
substituteKnownExpression lookupVar = go
  where
    go :: PExpression -> PExpression
    go expr = case expr of
      Const x -> Const x
      Variable var -> case lookupVar var of
        Nothing -> Variable var
        Just val -> Const val
      MoveBy pe ve -> MoveBy (go pe) (go ve)
      ScaleBy ve scalar -> ScaleBy (go ve) scalar
      Invert ve -> Invert (go ve)

evalNullaryEquation :: PEquation -> Maybe (String, Pos)
evalNullaryEquation (Equation name expr) = do
  val <- evalNullaryExpr expr
  return (name, val)

-- Returns Nothing if the equation is not nullary
evalNullaryExpr :: PExpression -> Maybe Pos
evalNullaryExpr expr = case expr of
  Const x -> Just x
  Variable _ -> Nothing
  MoveBy pe ve -> do
    p <- evalNullaryExpr pe
    v <- evalNullaryExpr ve
    return (p `moveBy` v)
  ScaleBy ve scalar -> do
    v <- evalNullaryExpr ve
    return (v `scaleBy` scalar)
  Invert ve -> do
    v <- evalNullaryExpr ve
    return $ invert v

invert :: Num a => Point2 a -> Point2 a
invert = (`scaleBy` (-1))

iterateUntilNoChange :: Eq a => (a -> a) -> a -> NonEmpty a
iterateUntilNoChange f = NE.fromList . takeUntilNoChange . iterate f

takeUntilNoChange :: Eq a => [a] -> [a]
takeUntilNoChange xs = case xs of
  (a : b : xs') -> if a == b then [a] else a : takeUntilNoChange (b : xs')
  _ -> xs

iterateUntilNothing :: forall a. (a -> Maybe a) -> a -> NonEmpty a
iterateUntilNothing f = go
  where
    go :: a -> NonEmpty a
    go x = case f x of
      Nothing -> NE.singleton x
      Just y -> x <| go y

-----------------------

findFirstUnaryNotIn :: [String] -> [PEquation] -> Maybe (PEquation)
findFirstUnaryNotIn disallowed = find (\eq@(Equation name _) -> notElem name disallowed && isUnary eq)

isUnary :: PEquation -> Bool
isUnary (Equation name expr) = length vars == 1 && name `notElem` vars
  where
    vars = uniqueVariablesInExpression expr

uniqueVariablesInExpression :: PExpression -> [String]
uniqueVariablesInExpression = nub . variablesInExpression

variablesInExpression :: PExpression -> [String]
variablesInExpression expr = case expr of
  Const _ -> []
  Variable var -> [var]
  MoveBy e1 e2 -> (variablesInExpression e1) ++ (variablesInExpression e2)
  ScaleBy e _ -> variablesInExpression e
  Invert e -> variablesInExpression e

substituteEquation :: String -> PExpression -> PEquation -> PEquation
substituteEquation name expr (Equation eName eExpr) = Equation eName $ substituteExpr name expr eExpr

substituteExpr :: String -> PExpression -> PExpression -> PExpression
substituteExpr toSubstitute substitution = go
  where
    go :: PExpression -> PExpression
    go expr = case expr of
      Const _ -> expr
      Variable var -> if var == toSubstitute then substitution else expr
      MoveBy e1 e2 -> MoveBy (go e1) (go e2)
      ScaleBy e scalar -> ScaleBy (go e) scalar
      Invert e -> Invert (go e)

----

-- Assume equations sorted
findDiffss :: [PEquation] -> ([(String, Pos)], [(String, String)])
findDiffss = catTuples . map findDiffs . groupBy ((==) `on` eName)

catTuples :: [([a], [b])] -> ([a], [b])
catTuples tuples = (concat as, concat bs)
  where
    (as, bs) = unzip tuples

-- Here all the equations have the same name.
findDiffs :: [PEquation] -> ([(String, Pos)], [(String, String)])
findDiffs equations = (varConstDiffs, varVarDiffs)
  where
    exprs = map eExpr equations
    exprPairs = [(e1, e2) | e1 <- exprs, e2 <- exprs]
    diffs = map (uncurry findSingleDiff) exprPairs
    varConstDiffs = mapMaybe varConstToJust diffs
    varVarDiffs = mapMaybe varVarToJust diffs

-- VarVarDiff should always have the smaller var on the left
data Diff = VarConstDiff String Pos | VarVarDiff String String | MoreDiffs | NoDiffs

varConstToJust :: Diff -> Maybe (String, Pos)
varConstToJust diff = case diff of
  VarConstDiff var val -> Just (var, val)
  _ -> Nothing

varVarToJust :: Diff -> Maybe (String, String)
varVarToJust diff = case diff of
  VarVarDiff v1 v2 -> Just (v1, v2)
  _ -> Nothing

findSingleDiff :: PExpression -> PExpression -> Diff
findSingleDiff expr1 expr2 = case (expr1, expr2) of
  (Variable v1, Variable v2) -> if v1 == v2 
    then NoDiffs 
    else VarVarDiff (min v1 v2) (max v1 v2)
  (Const x, Variable var) -> VarConstDiff var x
  (Variable var, Const x) -> VarConstDiff var x
  (Const x, Const y) -> if x == y then NoDiffs else MoreDiffs
  (MoveBy e1 e2, MoveBy f1 f2) -> let
    diff1 = findSingleDiff e1 f1
    diff2 = findSingleDiff e2 f2
    in catDiffs diff1 diff2
  (ScaleBy e s, ScaleBy f t) -> if s == t
    then findSingleDiff e f
    else MoreDiffs
  (Invert e, Invert f) -> findSingleDiff e f
  _ -> MoreDiffs

catDiffs :: Diff -> Diff -> Diff
catDiffs d1 d2 = case d1 of
  MoreDiffs -> MoreDiffs
  NoDiffs -> d2
  _ -> case d2 of
    NoDiffs -> d1
    _ -> MoreDiffs