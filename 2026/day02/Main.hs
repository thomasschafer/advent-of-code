module Main (main) where

import Data.List (sortBy)
import Data.Ord (Down (Down), comparing)
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

toInts :: Char -> Int
toInts 'r' = 0
toInts 'o' = 1
toInts 'y' = 2
toInts 'g' = 3
toInts 'b' = 4
toInts 'v' = 5

parse :: String -> [Int]
parse = map toInts . (\[l] -> l) . lines

part1 :: String -> Int
part1 = foldl update 0 . parse
  where
    update pos next =
      pos + (next - posAdj) + (if next <= posAdj then 6 else 0)
      where
        posAdj = pos `mod` 6

-- todo: put zeros at start, add synthetic 0
part2 :: String -> Int
part2 = sum . traceShowId . map (uncurry dist) . traceShowId . (zip <*> tail) . sortBy (comparing Down) . map (\x -> if x == 0 then 6 else x) . (0 :) . parse
  where
    dist a b
      | a == b = 6
      | otherwise = (b - a) `mod` 6
