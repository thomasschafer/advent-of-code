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

solve :: Bool -> String -> Int
solve order = sum . traceShowId . map (uncurry dist) . traceShowId . (zip <*> tail) . f . (0 :) . parse
  where
    f
      | order = sortBy (comparing Down) . map (\x -> if x == 0 then 6 else x)
      | otherwise = id

    dist a b
      | a == b = 6
      | otherwise = (b - a) `mod` 6

part1, part2 :: String -> Int
part1 = solve False
part2 = solve True
