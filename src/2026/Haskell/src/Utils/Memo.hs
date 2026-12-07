module Utils.Memo (
  Memo,
  runMemo,
  memoize
) where
import           Control.Monad.State (MonadState (get, put), State, evalState)
import           Data.Map            (Map)
import qualified Data.Map            as Map

type Memo a b = State (Map a b) b

runMemo :: Memo a b -> b
runMemo m = evalState m Map.empty

memoize :: Ord a => (a -> b) -> a -> Memo a b
memoize f a = do
  memoMap <- get
  case Map.lookup a memoMap of
    Just res -> return res
    Nothing  -> do
      let res = f a
      put $ Map.insert a res memoMap
      return res
