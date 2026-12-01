module Main (main) where

import           AoCUtils.Config      (mkConfig)
import           AoCUtils.Interactive (aocMain)
import           Solvers              (solvers)

inputPath :: FilePath
inputPath = "../../../data/inputs/2026"

resultsPath :: FilePath
resultsPath = "../../../data/results/2026"

main :: IO ()
main = aocMain $ mkConfig solvers inputPath resultsPath custom

custom :: String -> IO ()
custom = undefined
