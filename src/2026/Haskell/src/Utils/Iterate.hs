{-# LANGUAGE ScopedTypeVariables #-}
module Utils.Iterate (
  iterateUntilNoChange,
  runUntilNoChange,
  iterateUntilNothing,
  runUntilNothing
) where
import Data.List.NonEmpty (NonEmpty, (<|))
import qualified Data.List.NonEmpty as NE

runUntilNoChange :: Eq a => (a -> a) -> a -> a
runUntilNoChange f = NE.last . iterateUntilNoChange f

iterateUntilNoChange :: Eq a => (a -> a) -> a -> NonEmpty a
iterateUntilNoChange f = NE.fromList . takeUntilNoChange . iterate f

takeUntilNoChange :: Eq a => [a] -> [a]
takeUntilNoChange xs = case xs of
  (a : b : xs') -> if a == b then [a] else a : takeUntilNoChange (b : xs')
  _ -> xs

runUntilNothing :: (a -> Maybe a) -> a -> a
runUntilNothing f = NE.last . iterateUntilNothing f

iterateUntilNothing :: forall a. (a -> Maybe a) -> a -> NonEmpty a
iterateUntilNothing f = go
  where
    go :: a -> NonEmpty a
    go x = case f x of
      Nothing -> NE.singleton x
      Just y -> x <| go y