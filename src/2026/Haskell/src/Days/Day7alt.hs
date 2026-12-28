{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Days.Day7alt (
  solve
) where
import Data.List (intercalate, isSubsequenceOf, sort, sortBy, nub, find)
import AoCUtils.Geometry (Point2 (P2), Point (scaleBy, moveBy))
import AoCUtils.Regex (parseSignedInts)
import Data.Char (isUpper)
import Data.Ord (comparing)
import AoCUtils.Days (Solver)
import Data.Map (Map)
import Data.List.NonEmpty (NonEmpty ((:|)), (<|))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Maybe (fromJust)

-- Represents an equation of the form 0 = na + mb + ... + const
-- Vars should be sorted by var and should not have duplicates
-- The coefficient should not be 0
data Equation a b = Equation {
  eVars :: NonEmpty (String, a),
  eConst :: b
} deriving (Eq, Ord)

degree :: PEquation -> Int
degree = length . eVars 

solve :: Solver
solve input = let
  equations = parseInput input
  sortedEquations = sort equations
  sortedByDegree = sortBy (comparing degree <> compare) equations
  startState = SolutionState Map.empty [] sortedByDegree
  afterReduction = NE.last $ iterateUntilNoChange reduceStep startState
  in (show afterReduction, "")

mkEquation :: (Num a, Eq a) => NonEmpty (String, a) -> b -> Equation a b
mkEquation vars const' = Equation vars' const'
  where
    vars' = NE.fromList $ filter (\(_, coeff) -> coeff /= 0) $ mergeVars $ sortBy (comparing fst) $ NE.toList vars

-- Assume vars sorted
mergeVars :: Num a => [(String, a)] -> [(String, a)]
mergeVars vars = case vars of
  (e1@(var1, coeff1) : e2@(var2, coeff2) : vars') -> if var1 == var2
    then mergeVars $ (var1, coeff1 + coeff2) : vars'
    else e1 : (mergeVars $ e2 : vars')
  _ -> vars

instance (Show a, Show b) => Show (Equation a b) where
  show :: Equation a b -> String
  show (Equation vars const') = "0 = " ++ intercalate " + " (map showVar $ NE.toList vars) ++ " + " ++ show const'

showVar :: Show a => (String, a) -> String
showVar (var, coefficient) = show coefficient ++ var

type Pos = Point2 Rational

type PEquation = Equation Rational Pos

parseInput :: String -> [PEquation]
parseInput = map parseLine . lines

parseLine :: String -> PEquation
parseLine input
  | "at" `isSubsequenceOf` input = mkExact name1 p
  | "from" `isSubsequenceOf` input = mkRelative name1 name2 p
  | "between" `isSubsequenceOf` input = mkBetween name1 name2 name3
  | otherwise = error "No parse"
  where
    (name1, line') = span (/= ' ') input
    ints = parseSignedInts input :: [Int]
    int1 = ints !! 0
    int2 = ints !! 1
    p = P2 (fromIntegral int1) (fromIntegral int2)
    (name2, line'') = span isUpper $ dropWhile (not . isUpper) line'
    name3 = takeWhile isUpper $ dropWhile (not . isUpper) line''

mkExact :: String -> Pos -> PEquation
mkExact a pos = mkEquation (NE.fromList [(a, -1)]) pos

mkRelative :: String -> String -> Pos -> PEquation
mkRelative a b v = mkEquation (NE.fromList [(a, -1), (b, 1)]) v

mkBetween :: String -> String -> String -> PEquation
mkBetween a b c = mkEquation (NE.fromList [(a, -2), (b, 1), (c, 1)]) (P2 0 0)

-- Known: The vars for which we know the exact value.
-- Substitutions: A list of 2nd degree equations. We have substituted these in unsolved.
-- Specifically, the first var in vars has been substituted.
-- Unsolved: The remaining unsolved equations
data SolutionState = SolutionState {
  sKnown :: Map String Pos,
  sSubstitutions :: [PEquation],
  sUnsolved :: [PEquation]
} deriving (Eq)

instance Show SolutionState where
  show :: SolutionState -> String
  show = showSolutionState

showSolutionState :: SolutionState -> String
showSolutionState (SolutionState known substitutions unsolved) = 
  "Known:\n\n" ++ showKnowns known ++ "\n\n" ++
  "Unsolved:\n\n" ++ showUnsolved unsolved ++ "\n\n" ++
  "Number of known variables: " ++ show (Map.size known) ++ "\n" ++
  "Number of 2nd degree substitutions: " ++ show (length substitutions) ++ "\n" ++
  "Number of unsolved equations: " ++ show (length unsolved) ++ "\n"

showKnowns :: Map String Pos -> String
showKnowns = unlines . map (uncurry showKnown) . Map.toAscList

showKnown :: String -> Pos -> String
showKnown var val = var ++ " = " ++ show val

showUnsolved :: [PEquation] -> String
showUnsolved = unlines . map show

solveTrivial :: SolutionState -> SolutionState
solveTrivial = NE.last . iterateUntilNoChange (substituteKnown . moveFirstDegreesToKnown) 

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

moveFirstDegreesToKnown :: SolutionState -> SolutionState
moveFirstDegreesToKnown (SolutionState known substitutions unsolved) = 
  SolutionState known' substitutions unsolved'
  where
    (firstDegree, unsolved') = span (\eq -> degree eq == 1) unsolved
    newKnownList = map (fromJust . solveFirstDegree) firstDegree
    known' = foldr (uncurry Map.insert) known newKnownList

-- Returns nothing if the equation is not a first-degree equation.
solveFirstDegree :: PEquation -> Maybe (String, Pos)
solveFirstDegree (Equation vars const') = case vars of
  (var, coeff) :| [] -> let
    val = scaleBy (const') (-1 / coeff)
    in Just (var, val)
  _ -> Nothing

substituteKnown :: SolutionState -> SolutionState
substituteKnown (SolutionState known substitutions unsolved) = 
  SolutionState known substitutions unsolved'
  where
    unsolved' = sortBy (comparing degree <> compare) $ map (substituteKnown' known) unsolved

substituteKnown' :: Map String Pos -> PEquation -> PEquation
substituteKnown' known (Equation vars const') = mkEquation (NE.fromList vars') newConst
  where
    vars' = NE.filter (\(var, _) -> not $ Map.member var known) vars
    newConst = foldr (uncurry $ trySubstituteKnown known) const' vars

trySubstituteKnown :: Map String Pos -> String -> Rational -> Pos -> Pos
trySubstituteKnown known var coeff constAcc = case Map.lookup var known of
  Nothing -> constAcc
  Just val -> moveBy (scaleBy val coeff) constAcc

----------

substituteFirstSecondDegree :: SolutionState -> Maybe SolutionState
substituteFirstSecondDegree (SolutionState known substitutions unsolved) = do
  firstSecondDegree <- find (\eq -> degree eq == 2) unsolved
  let unsolved' = filter (\eq -> eq /= firstSecondDegree) unsolved
  let firstSecondDegree' = normalize firstSecondDegree
  let substitutions' = firstSecondDegree' : substitutions
  let unsolved'' = performSubstitution firstSecondDegree' unsolved'
  return $ SolutionState known substitutions' unsolved''

-- Coefficient of the first var should be 1
normalize :: PEquation -> PEquation
normalize (Equation vars const') = case vars of
  ((_, coeff) :| _) -> mkEquation 
    (NE.map (\(var, coeff') -> (var, coeff' / coeff)) vars) 
    (scaleBy const' (1 / coeff))

performSubstitution :: PEquation -> [PEquation] -> [PEquation]
performSubstitution substitution = map (performSubstitution' substitution)

performSubstitution' :: PEquation -> PEquation -> PEquation
performSubstitution' substitution eq
  | _coeff /= 1 = error "Coefficient must be 1 in order to perform substitution."
  | otherwise = case find (\(var, _) -> var == subVar) $ eVars eq of
    Nothing -> eq -- Sub variable is not present, nothing to sub.
    Just (_, eqCoeff) -> let
      vars = NE.filter (\(var, _) -> var /= subVar) $ eVars eq
      newVars = map (\(var, coeff) -> (var, - coeff * eqCoeff)) $ NE.tail $ eVars substitution
      vars' = vars ++ newVars
      newConst = scaleBy (eConst substitution) (-eqCoeff)
      const' = eConst eq `moveBy` newConst
      in mkEquation (NE.fromList vars') const'
  where
    (subVar, _coeff) = NE.head $ eVars substitution

--

reduceStep :: SolutionState -> SolutionState
reduceStep state = let
  afterTrivial = solveTrivial state
  afterSecondDegreeSubs = NE.last $ iterateUntilNothing substituteFirstSecondDegree afterTrivial
  in afterSecondDegreeSubs