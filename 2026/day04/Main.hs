module Main (main) where

import Control.Arrow (Arrow (first), second)
import Data.Bifunctor (bimap)
import Data.HashMap.Strict qualified as HM
import Data.List (dropWhileEnd)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

numInstructions :: String -> Int
numInstructions [] = 1
numInstructions s = head $ filter isValidCompression [1 .. length s]
  where
    sChars = filter ((/= '?') . snd) $ zip [1 ..] s
    isValidCompression l = all ((== 1) . S.size) . HM.elems . HM.fromListWith S.union $ map (bimap (`mod` l) S.singleton) sChars

-- required = HM.fromListWith S.union . map (second S.singleton) . filter ((/= '?') . fst) $ zip s [0 ..]

-- generate candidates: for each char with N indices, between 1 and N candidate indices, picked from original and all divisors of all numbers

part1 :: String -> Int
part1 = sum . map (numInstructions . dropWhileEnd (== '?')) . lines

part2 :: String -> Int
part2 = undefined
