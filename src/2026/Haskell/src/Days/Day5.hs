{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}
module Days.Day5 (solve) where
import           AoCUtils.Days       (Solver)
import           Control.Monad.State (MonadState (get, put), State, execState)
import           Data.Set            (Set)
import qualified Data.Set            as Set

data Button = Append Char | Multiply Int | Divide Int | Replace Char Char | Oct | Backspace
  deriving (Show)

solve :: Solver
solve input = let
  buttons = parseButtons $ init input
  part1 = solve1 buttons
  part2 = solve2 buttons
  in (show part1, show part2)

-- Parsing -----------------------------------------

parseButtons :: String -> [Button]
parseButtons "" = []
parseButtons text = parseButton buttonText : parseButtons (tail remainder)
  where
    text' = tail $ dropWhile (/= '[') text
    (buttonText, remainder) = span (/= ']') text'

parseButton :: String -> Button
parseButton text = case head text of
  '*' -> Multiply $ digitAt' 1
  '/' -> Divide $ digitAt' 1
  'o' -> Oct
  'b' -> Backspace
  _ -> if length text == 1
    then Append $ head text
    else Replace (head text) (text !! 3)
  where
    digitAt' = digitAt text

digitAt :: String -> Int -> Int
digitAt text i = read [text !! i]

-- Solving----------------------------------------------

solve1 :: [Button] -> Int
solve1 = countPossibleNumbers isValid1

isValid1 :: ValidStateFun
isValid1 depth _ _ = depth <= 3

solve2 :: [Button] -> Int
solve2 = countPossibleNumbers isValid2

isValid2 :: ValidStateFun
isValid2 _ number explored
  | Set.member number explored = False
  | otherwise = number < 10000

-- General ---------------------

type ValidStateFun = Int -> Int -> Set Int -> Bool

countPossibleNumbers :: ValidStateFun -> [Button] -> Int
countPossibleNumbers isValidState buttons = sum $ Set.toList numbers
  where
    numbers = execState (explorePossibleNumbers isValidState buttons 0) Set.empty

-- The state is the set of valid numbers that we have encountered so far.
explorePossibleNumbers :: ValidStateFun -> [Button] -> Int -> State (Set Int) ()
explorePossibleNumbers isValidState buttons = go 0
  where
    go :: Int -> Int -> State (Set Int) ()
    go depth number = do
      explored <- get
      if not $ isValidState depth number explored
        then return ()
        else do
          put (Set.insert number explored)
          let newNumbers = map (pressButton number) buttons
          mapM_ (go (depth + 1)) newNumbers

pressButton :: Int -> Button -> Int
pressButton n button = case button of
  Append a    -> append a nString
  Multiply a  -> n * a
  Divide a    -> n `div` a
  Replace a b -> read $ replace a b nString
  Oct         -> read $ toOct n
  Backspace   -> read $ backspace nString
  where
    nString = show n

append :: Char -> String -> Int
append c nString = case nString of
  "0" -> read [c]
  _   -> read (nString ++ [c])

replace :: Eq a => a -> a -> [a] -> [a]
replace from to = map (\c -> if c == from then to else c)

toOct :: Int -> String
toOct n = case toOct' n "" of
  ""  -> "0"
  res -> res

toOct' :: Int -> String -> String
toOct' n digits
  | n == 0 = digits
  | otherwise = toOct' n' (digit : digits)
  where
    digit = head $ show $ n `mod` 8
    n' = n `div` 8

backspace :: String -> String
backspace nString = case init nString of
  ""  -> "0"
  res -> res
