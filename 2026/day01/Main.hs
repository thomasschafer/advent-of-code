module Main (main) where

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.Hashable (Hashable)
import Data.List (sort, sortBy)
import Data.Ord (Down (Down), comparing)
import Data.Tuple (swap)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

counts :: (Eq a, Hashable a) => [a] -> HashMap a Int
counts = HM.fromListWith (+) . map (,1)

solve :: Bool -> String -> Int
solve rev =
  product
    . map snd
    . take 3
    . (if rev then sortBy (comparing Down) else sort)
    . map swap
    . HM.toList
    . counts
    . map (read :: String -> Int)
    . lines

part1, part2 :: String -> Int
part1 = solve True
part2 = solve False
