{-# LANGUAGE InstanceSigs #-}
module Days.Day7.Equation (
  Equation(eVars, eConst),
  mkEquation,
  degree,
  normalize,
  substituteFirstVar,
  constantToMapping
) where
import Data.Ord (comparing)
import Data.List (sortBy, intercalate)
import Utils.Safe (findPop, safeUncons)
import Days.Day7.Algebra (Module (mScale), AdditiveGroup (agAdd, agNegate, agZero), Unital (uOne))

-- Represents an equation of the form 0 = na + mb + ... + const
-- Vars should be sorted by var and should not have duplicates
-- The coefficient should not be 0
data Equation s v = Equation {
  eVars :: [(String, s)],
  eConst :: v
} deriving (Eq, Ord)

-- Construction ---------------------------------

mkEquation :: (Eq s, AdditiveGroup s) => [(String, s)] -> v -> Equation s v
mkEquation vars const' = let
  merged = mergeVars $ sortBy (comparing fst) vars
  nonZeroVars = filter (\(_, coeff) -> coeff /= agZero) merged
  in Equation nonZeroVars const'

-- Assume vars sorted
mergeVars :: AdditiveGroup s => [(String, s)] -> [(String, s)]
mergeVars vars = case vars of
  (e1@(var1, coeff1) : e2@(var2, coeff2) : vars') -> if var1 == var2
    then mergeVars $ (var1, coeff1 `agAdd` coeff2) : vars'
    else e1 : (mergeVars $ e2 : vars')
  _ -> vars

-- Queries ------------------------------------

degree :: Equation s v -> Int
degree = length . eVars 

constantToMapping :: (Module s v, Fractional s, Eq s, AdditiveGroup s) => Equation s v -> Maybe (String, v)
constantToMapping eq = case eVars eq of
  [(var, _)] -> do
    eq' <- normalize eq
    let const' = agNegate $ eConst eq'
    return (var, const')
  _ -> Nothing

-- Mutation ----------------------------------

-- Makes the coefficient of the first variable 1
-- Returns nothing if the equation is equivalent to 0 = 0, i.e. has no vars.
normalize :: (Module s v, Fractional s, Eq s, AdditiveGroup s) => Equation s v -> Maybe (Equation s v)
normalize eq = case vars of
  [] -> Nothing
  ((_, coeff) : _) -> let
    coeffInverse = recip coeff
    scaledVars = map (\(var, coeff') -> (var, coeff' * coeffInverse)) vars
    scaledConst = mScale coeffInverse const'
    in Just $ mkEquation scaledVars scaledConst
  where
    vars = eVars eq
    const' = eConst eq

-- Substitutes the first variable of substitution in eq.
-- Substitution equation must have at least one variable, and the coefficient of the first variable must be 1.
-- Returns Nothing if any of these are not met.
substituteFirstVar :: (Module s v, Eq s, Unital s, Module s s) => Equation s v -> Equation s v -> Maybe (Equation s v)
substituteFirstVar substitution eq = do
  ((subVar, _subCoeff), substitutionVars) <- safeUncons $ eVars substitution
  if _subCoeff /= uOne then Nothing else case findPop (\(var, _) -> var == subVar) $ eVars eq of
    Nothing -> Just eq -- Sub variable is not present, nothing to sub.
    Just ((_, eqCoeff), oldVars) -> do
      let scalar = agNegate eqCoeff
      let scaledSubstitutionVars = scaleVars scalar substitutionVars
      let vars' = oldVars ++ scaledSubstitutionVars
      let scaledSubstitutionConst = mScale scalar (eConst substitution)
      let const' = eConst eq `agAdd` scaledSubstitutionConst
      return $ mkEquation vars' const'

scaleVars :: Module s s => s -> [(String, s)] -> [(String, s)]
scaleVars scalar = map (\(var, coeff) -> (var, mScale scalar coeff))

-- Instances ------------------------

instance (Show s, Show v) => Show (Equation s v) where
  show :: Equation s v -> String
  show (Equation vars const') = "0 = " ++ rightHandSide
    where
      rightHandSide = case vars of
        [] -> show const'
        _ -> intercalate " + " (map showVar vars) ++ " + " ++ show const'

showVar :: Show s => (String, s) -> String
showVar (var, coefficient) = show coefficient ++ var