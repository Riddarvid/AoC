{-# LANGUAGE ScopedTypeVariables #-}
module Utils.Safe (
  safeHead,
  safeTail,
  safeUncons,
  findPop,
  ratioToIntegral
) where
import Data.Ratio (numerator, denominator, Ratio)

safeHead :: [a] -> Maybe a
safeHead xs = fst <$> safeUncons xs

safeTail :: [a] -> Maybe [a]
safeTail xs = snd <$> safeUncons xs

safeUncons :: [a] -> Maybe (a, [a])
safeUncons xs = case xs of
  [] -> Nothing
  (x : xs') -> Just (x, xs')

findPop :: forall a. (a -> Bool) -> [a] -> Maybe (a, [a])
findPop p = go
  where
    go :: [a] -> Maybe (a, [a])
    go xs = do
      (x, xs') <- safeUncons xs
      if p x 
        then return (x, xs') 
        else do
          (found, xs'') <- go xs'
          return (found, x : xs'')

ratioToIntegral :: (Eq a, Num a) => Ratio a -> Maybe a
ratioToIntegral r
  | denominator r == 1 = Just $ numerator r
  | otherwise = Nothing