module Main (main) where

import Data.Bifunctor (bimap)
import Data.HashMap.Strict qualified as HM
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

numInstructions :: String -> Int
numInstructions s = until valid succ 1
  where
    sChars = filter ((/= '?') . snd) $ zip [1 ..] s
    valid l = all ((== 1) . S.size) . HM.fromListWith (<>) $ map (bimap (`mod` l) S.singleton) sChars

part1 :: String -> Int
part1 = sum . map numInstructions . lines

part2 :: String -> Int
part2 = numInstructions . filter (/= '\n')
