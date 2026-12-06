module Main (main) where

import Aoc (toTuple)
import Data.Bifunctor (bimap)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.List.Split (splitOn)
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as S
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

uniqueOn :: (Ord b) => (a -> b) -> [a] -> [a]
uniqueOn p = go S.empty
  where
    go _ [] = []
    go seen (x : xs)
      | k `S.member` seen = go seen xs
      | otherwise = x : go (S.insert k seen) xs
      where
        k = p x

findDuplicate :: (Ord a) => [a] -> a
findDuplicate = go S.empty
  where
    go seen (x : xs)
      | x `S.member` seen = x
      | otherwise = go (S.insert x seen) xs

buildGraph :: String -> HashMap Int [Int]
buildGraph = HM.fromListWith (++) . concatMap parse . lines
  where
    parse =
      (\(k, vs) -> [x | v <- vs, x <- [(k, [v]), (v, [k])]])
        . bimap read (map read . splitOn ",")
        . toTuple
        . splitOn "-"

findCentre :: HashMap Int [Int] -> Int
findCentre h = diagonalPath !! (length diagonalPath `div` 2)
  where
    (corner, cornerNeighbors) = head . HM.toList $ HM.filter ((== 2) . length) h
    diagonalPath = traceShowId $ go S.empty corner
      where
        go :: Set Int -> Int -> [Int]
        go seen cur
          | null n2 = [cur]
          | otherwise = cur : go seen'' cur'
          where
            neighs = fromJust . flip HM.lookup h

            n1 = filter (not . (`S.member` seen)) $ neighs $ traceShowId cur
            seen' = foldr S.insert seen $ cur : n1
            n2 = filter (not . (`S.member` seen')) $ concatMap neighs n1
            seen'' = foldr S.insert seen' n2
            cur' = findDuplicate n2

part1 :: String -> Int
part1 = findCentre . buildGraph

part2 :: String -> Int
part2 = undefined
