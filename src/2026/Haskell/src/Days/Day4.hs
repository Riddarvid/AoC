module Days.Day4 (solve) where
import           AoCUtils.Days (Solver)
import           Data.List     (find)
import           Data.Maybe    (fromJust)

type Barcode = [Maybe Char]

solve :: Solver
solve input = let
  barcodes = parseInput input
  part1 = solve1 barcodes
  part2 = solve2 barcodes
  in (show part1, show part2)

parseInput :: String -> [Barcode]
parseInput = map parseBarcode . lines

parseBarcode :: String -> Barcode
parseBarcode = map (\c -> if c == '?' then Nothing else Just c)

solve1 :: [Barcode] -> Int
solve1 = sum . map findMinInstructions

solve2 :: [Barcode] -> Int
solve2 = findMinInstructions . concat

findMinInstructions :: Barcode -> Int
findMinInstructions barcode = fromJust $ find (isValidCodeLength barcode) [1 ..]

isValidCodeLength :: Barcode -> Int -> Bool
isValidCodeLength barcode = flip doOffsetsMapToUniqueElement barcode

doOffsetsMapToUniqueElement :: Int -> Barcode -> Bool
doOffsetsMapToUniqueElement n = go $ replicate n Nothing
  where
    go :: [Maybe Char] -> Barcode -> Bool
    go _ [] = True
    go representatives barcode = case tryMergePairs pairs of
      Nothing               -> False
      Just representatives' -> go representatives' barcode'
      where
        (candidates, barcode') = splitAt n barcode
        pairs = zip candidates representatives

tryMergePairs :: Eq a => [(Maybe a, Maybe a)] -> Maybe [Maybe a]
tryMergePairs = mapM (uncurry tryMergePair)

-- Returns nothing if the merge was not possible.
tryMergePair :: Eq a => Maybe a -> Maybe a -> Maybe (Maybe a)
tryMergePair a b = case a of
  Nothing -> Just b
  Just a' -> case b of
    Nothing -> Just a
    Just b' -> if a' == b' then Just a else Nothing
