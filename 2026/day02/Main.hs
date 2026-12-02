module Main (main) where

import Data.List (elemIndex)
import Data.Map qualified as M
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

solve :: ([Int] -> [Int]) -> String -> Int
solve order = sum . (zipWith dist <*> tail) . order . (6 :) . parse
  where
    parse = mapMaybe $ (succ <$>) . (`elemIndex` "oygbvr")
    dist a b = ((b - a - 1) `mod` 6) + 1

part1, part2 :: String -> Int
part1 = solve id
part2 =
  solve $
    concatMap (uncurry $ flip replicate) . M.toDescList . M.fromListWith (+) . map (,1)
