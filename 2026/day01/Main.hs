module Main (main) where

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.Hashable (Hashable)
import Data.List (sortBy)
import Data.Ord (Down (Down), comparing)
import Data.Tuple (swap)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

counts :: (Eq a, Hashable a) => [a] -> HashMap a Int
counts = HM.fromListWith (+) . map (,1)

part1 :: String -> Int
part1 = product . map snd . take 3 . sortBy (comparing Down) . map swap . HM.toList . counts . map (read :: String -> Int) . lines

part2 :: String -> Int
part2 = undefined
