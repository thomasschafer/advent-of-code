module Main (main) where

import Data.Bifunctor (bimap)
import Data.HashMap.Strict qualified as HM
import Data.List (dropWhileEnd)
import Data.Set qualified as S
import Debug.Trace (traceId, traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

numInstructions :: String -> Int
numInstructions [] = 1
numInstructions s' = head $ filter isValidCompression [1 .. length s']
  where
    s = dropWhileEnd (== '?') s'
    sChars = filter ((/= '?') . snd) $ zip [1 ..] s
    isValidCompression l = all ((== 1) . S.size) . HM.elems . HM.fromListWith S.union $ map (bimap (`mod` l) S.singleton) sChars

part1 :: String -> Int
part1 = sum . map numInstructions . lines

part2 :: String -> Int
part2 = numInstructions . filter (/= '\n')
