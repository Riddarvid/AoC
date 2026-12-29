{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Days.Day7 (
  solve
) where
import Data.List (isSubsequenceOf, sortBy, find)
import AoCUtils.Geometry (Point2 (P2), Point (scaleBy, moveBy))
import AoCUtils.Regex (parseSignedInts)
import Data.Char (isUpper)
import Data.Ord (comparing)
import AoCUtils.Days (Solver)
import Data.Map (Map)
import Data.List.NonEmpty (NonEmpty, (<|))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Maybe (fromJust)
import Days.Day7.Equation (Equation (eVars, eConst), degree, mkEquation, normalize, substituteFirstVar)
import Utils.Safe (ratioToIntegral)

solve :: Solver
solve input = let
  equations = parseInput input
  solved = solveAsFarAsPossible equations
  part1 = solve1 solved
  part2 = solve2 solved
  in (showSolution part1, showSolution part2)

type Pos = Point2 Rational

type PEquation = Equation Rational Pos

-- Parsing ---------------------------------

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
mkExact a pos = mkEquation [(a, -1)] pos

mkRelative :: String -> String -> Pos -> PEquation
mkRelative a b v = mkEquation [(a, -1), (b, 1)] v

mkBetween :: String -> String -> String -> PEquation
mkBetween a b c = mkEquation [(a, -2), (b, 1), (c, 1)] (P2 0 0)

-- Showing --------------------------

showSolution :: Pos -> String
showSolution (P2 x y) = show x' ++ "," ++ show y'
  where
    x' = fromJust $ ratioToIntegral x
    y' = fromJust $ ratioToIntegral y

-- Solution -------------------------

solve1 :: Map String Pos -> Pos
solve1 = fromJust . Map.lookup "SHOVEL"

solve2 :: Map String Pos -> Pos
solve2 = fromJust . Map.lookup "X"

solveAsFarAsPossible :: [PEquation] -> Map String Pos
solveAsFarAsPossible equations = sKnown afterReduction
  where
    sortedByDegree = sortBy (comparing degree <> compare) equations
    startState = SolutionState Map.empty [] sortedByDegree
    afterReduction = reduceAsFarAsPossible startState

-- Known: The vars for which we know the exact value.
-- Substitutions: A list of 2nd degree equations. We have substituted these in unsolved.
-- Specifically, the first var in vars has been substituted.
-- Unsolved: The remaining unsolved equations
data SolutionState = SolutionState {
  sKnown :: Map String Pos,
  sSubstitutions :: [PEquation],
  sUnsolved :: [PEquation]
} deriving (Eq)

reduceAsFarAsPossible :: SolutionState -> SolutionState
reduceAsFarAsPossible = NE.last . iterateUntilNoChange reduceStep

reduceStep :: SolutionState -> SolutionState
reduceStep state = let
  afterTrivial = solveTrivial state
  afterSecondDegreeSubs = substituteAllSecondDegrees afterTrivial
  afterReAddingSubstitutions = reAddSubstitutions afterSecondDegreeSubs
  in afterReAddingSubstitutions

-- Trivial ----------------------------------

solveTrivial :: SolutionState -> SolutionState
solveTrivial = NE.last . iterateUntilNoChange (substituteKnown . moveFirstDegreesToKnown) 

moveFirstDegreesToKnown :: SolutionState -> SolutionState
moveFirstDegreesToKnown (SolutionState known substitutions unsolved) = 
  SolutionState known' substitutions unsolved'
  where
    (firstDegree, unsolved') = span (\eq -> degree eq == 1) unsolved
    newKnownList = map (fromJust . solveFirstDegree) firstDegree
    known' = foldr (uncurry Map.insert) known newKnownList

-- Returns nothing if the equation is not a first-degree equation.
solveFirstDegree :: PEquation -> Maybe (String, Pos)
solveFirstDegree eq = case vars of
  [(var, coeff)] -> let
    val = scaleBy (const') (-1 / coeff)
    in Just (var, val)
  _ -> Nothing
  where
    vars = eVars eq
    const' = eConst eq

substituteKnown :: SolutionState -> SolutionState
substituteKnown (SolutionState known substitutions unsolved) = 
  SolutionState known substitutions unsolved'
  where
    unsolved' = sortBy (comparing degree <> compare) $ map (substituteKnown' known) unsolved

substituteKnown' :: Map String Pos -> PEquation -> PEquation
substituteKnown' known eq = mkEquation vars' newConst
  where
    vars = eVars eq
    const' = eConst eq
    vars' = filter (\(var, _) -> not $ Map.member var known) vars
    newConst = foldr (uncurry $ trySubstituteKnown known) const' vars

trySubstituteKnown :: Map String Pos -> String -> Rational -> Pos -> Pos
trySubstituteKnown known var coeff constAcc = case Map.lookup var known of
  Nothing -> constAcc
  Just val -> moveBy (scaleBy val coeff) constAcc

----------

substituteAllSecondDegrees :: SolutionState -> SolutionState
substituteAllSecondDegrees = NE.last . iterateUntilNothing substituteFirstSecondDegree

substituteFirstSecondDegree :: SolutionState -> Maybe SolutionState
substituteFirstSecondDegree (SolutionState known substitutions unsolved) = do
  firstSecondDegree <- find (\eq -> degree eq == 2) unsolved
  let unsolved' = filter (\eq -> eq /= firstSecondDegree) unsolved
  firstSecondDegree' <- normalize firstSecondDegree
  let substitutions' = firstSecondDegree' : substitutions
  unsolved'' <- performSubstitution firstSecondDegree' unsolved'
  return $ SolutionState known substitutions' unsolved''

performSubstitution :: PEquation -> [PEquation] -> Maybe [PEquation]
performSubstitution substitution = mapM (substituteFirstVar substitution)

reAddSubstitutions :: SolutionState -> SolutionState
reAddSubstitutions (SolutionState known substitutions solved) = 
  SolutionState known [] (substitutions ++ solved)

-- Utils --------------------------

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

-- Debugging -----------------------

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
