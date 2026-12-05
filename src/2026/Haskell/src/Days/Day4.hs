module Days.Day4 (solve) where
import AoCUtils.Days (Solver)
import Data.List (find)
import Data.Maybe (fromJust, catMaybes)

newtype Barcode = Barcode {
  unBarcode :: [Maybe Char]
}

solve :: Solver
solve input = let
  barcodes = parseInput input
  part1 = solve1 barcodes
  part2 = solve2 barcodes
  in (show part1, show part2)

parseInput :: String -> [Barcode]
parseInput = map parseBarcode . lines

parseBarcode :: String -> Barcode
parseBarcode = Barcode . map (\c -> if c == '?' then Nothing else Just c)

solve1 :: [Barcode] -> Int
solve1 = sum . map findMinInstructions

solve2 :: [Barcode] -> Int
solve2 = findMinInstructions . mergeBarcodes

mergeBarcodes :: [Barcode] -> Barcode
mergeBarcodes = Barcode . concatMap unBarcode

findMinInstructions :: Barcode -> Int
findMinInstructions barcode = fromJust $ find (isValidCodeLength barcode) [1 ..]

isValidCodeLength :: Barcode -> Int -> Bool
isValidCodeLength (Barcode barcode) cycleLength = all isValidOffsetList $ splitIntoNLists cycleLength barcode

isValidOffsetList :: [Maybe Char] -> Bool
isValidOffsetList = allSame . catMaybes

splitIntoNLists :: Int -> [a] -> [[a]]
splitIntoNLists n xs = case xs of
  [] -> replicate n []
  _ -> appendIfHeadExists heads tails
  where
    (heads, xs') = splitAt n xs
    tails = splitIntoNLists n xs'

appendIfHeadExists :: [a] -> [[a]] -> [[a]]
appendIfHeadExists [] tails = tails
appendIfHeadExists (x : heads) (xs : tails) = (x : xs) : appendIfHeadExists heads tails
appendIfHeadExists _ [] = error "Tails should be at least as long as heads"

allSame :: Eq a => [a] -> Bool
allSame xs = case xs of
  (x : xs') -> all (== x) xs'
  [] -> True
