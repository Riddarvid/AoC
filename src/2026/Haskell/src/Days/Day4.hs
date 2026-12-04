module Days.Day4 (solve) where
import AoCUtils.Days (Solver)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.List (sort)
import qualified Data.Set as Set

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
findMinInstructions barcode = length (takeWhile not $ map (isValidCodeLength indexMap) [1 .. ]) + 1
  where
    indexMap = createIndexMap barcode

createIndexMap :: Barcode -> Map Char [Int]
createIndexMap (Barcode colors) = foldl storeIndex Map.empty $ zip [0 ..] colors

storeIndex :: Map Char [Int] -> (Int, Maybe Char) -> Map Char [Int]
storeIndex indexMap (index, color') = case color' of
  Nothing -> indexMap
  Just color -> Map.insert color indexList indexMap
    where
      indexList = case Map.lookup color indexMap of
        Nothing -> [index]
        Just indexList' -> index : indexList'

-- For each color, compute what indexes it would need to have (index % cycle length)
-- Then check that the lists for each color do not overlap
isValidCodeLength :: Map Char [Int] -> Int -> Bool
isValidCodeLength indexMap cycleLength = 
  not $ hasDuplicates $ sort $ concatMap (findOffsets cycleLength . snd) (Map.toList indexMap)

findOffsets :: Int -> [Int] -> [Int]
findOffsets cycleLength = Set.toList . Set.fromList . map (`mod` cycleLength)

hasDuplicates :: Eq a => [a] -> Bool
hasDuplicates xs = case xs of
  (x : y : xs') -> (x == y) || hasDuplicates (y : xs')
  _ -> False
