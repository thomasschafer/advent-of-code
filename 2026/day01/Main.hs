module Main (main) where

import Aoc (freqCounts, (...))
import Control.Arrow (first)
import Data.HashMap.Strict qualified as HM
import Data.Heap qualified as H
import Data.Tuple (swap)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

topN :: forall a. (Ord a) => [a] -> [a]
topN =
  H.toList
    . uncurry (foldl (H.drop 1 ... flip H.insert))
    . first (H.fromList :: [a] -> H.MinHeap a)
    . splitAt 3

data SortType = Min | Max

solve :: SortType -> String -> Int
solve sortType =
  product
    . map snd
    . topN
    . map (first sng . swap)
    . HM.toList
    . freqCounts
    . map (read :: String -> Int)
    . lines
  where
    sng = case sortType of
      Min -> negate
      Max -> id

part1, part2 :: String -> Int
part1 = solve Max
part2 = solve Min
