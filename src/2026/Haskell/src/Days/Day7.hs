{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Days.Day7 (
  solve
) where
import Data.List (isSubsequenceOf)
import AoCUtils.Geometry (Point2 (P2))
import AoCUtils.Regex (parseSignedInts)
import Data.Char (isUpper)
import AoCUtils.Days (Solver)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromJust, mapMaybe)
import Days.Day7.Equation (Equation, degree, mkEquation, normalize, substituteFirstVar, constantToMapping)
import Utils.Safe (ratioToIntegral)
import Days.Day7.Algebra (Module, Unital)

solve :: Solver
solve input = let
  equations = parseInput input
  solved = fromJust $ substituteAsFarAsPossible equations
  mapping = Map.fromList $ mapMaybe constantToMapping solved
  part1 = solve1 mapping
  part2 = solve2 mapping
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

substituteAsFarAsPossible :: forall s v. (Fractional s, Eq s, Module s v, Unital s, Module s s) => 
  [Equation s v] -> Maybe [Equation s v]
substituteAsFarAsPossible = go []
  where
    go :: [Equation s v] -> [Equation s v] -> Maybe [Equation s v]
    go done rest = case rest of
      [] -> Just done
      (eq : rest') -> do
        normEq <- normalize eq
        done' <- mapM (substituteFirstVar normEq) done
        rest'' <- mapM (substituteFirstVar normEq) rest'
        let done'' = eq : done'
        let rest''' = (filter ((> 0) . degree) rest'')
        go done'' rest'''
