module Main (main) where

import Aoc (toList, toTuple)
import Control.Arrow ((***))
import Control.Monad (join)
import Data.Bifunctor (bimap)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Tuple (swap)
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

buildGraph :: String -> HashMap Int [Int]
buildGraph = HM.fromListWith (++) . concatMap parse . lines
  where
    parse =
      (\(k, vs) -> [x | v <- vs, x <- [(k, [v]), (v, [k])]])
        . bimap read (map read . splitOn ",")
        . toTuple
        . splitOn "-"

toGrid :: HashMap Int [Int] -> [[Int]]
toGrid h = go S.empty top
  where
    neighs = fromJust . flip HM.lookup h

    (corner, [cn1, _]) = head . HM.toList $ HM.filter ((== 2) . length) h
    top = build corner cn1
      where
        build prev cur
          | length ns == 2 = [prev, cur]
          | otherwise = prev : build cur topNeigh
          where
            ns = neighs cur
            [topNeigh] = filter (\n -> n /= prev && length (neighs n) <= 3) ns

    go _ [] = []
    go prev cur = cur : go (S.fromList cur) nxt
      where
        prevAndCur = prev `S.union` S.fromList cur
        nxt = concatMap (filter (not . (`S.member` prevAndCur)) . neighs) cur

part1 :: String -> Int
part1 = middle . middle . toGrid . buildGraph
  where
    middle xs = xs !! (length xs `div` 2)

flattenWithCoords :: [[a]] -> [((Int, Int), a)]
flattenWithCoords xs = [((r, c), x) | (r, row) <- zip [0 ..] xs, (c, x) <- zip [0 ..] row]

-- (47,30) -> 1
-- (29,59) -> 2
-- (56,35) -> 3
-- ID 2026?
part2 :: String -> String
part2 s = intercalate "," . map show . toList . transformCoords $ coordsOf 2026
  where
    grid = flattenWithCoords . toGrid $ buildGraph s
    coordsOf x = (\[(cs, _)] -> cs) $ filter ((== x) . snd) grid
    cs@[c1, c2, c3] = init . traceShowId $ map coordsOf [1, 2, 3, 2026]
    diff1To2@(rd, cd) = (fst c2 - fst c1, snd c2 - snd c1)
    swapIfNeeded = if (abs rd) == 18 then id else swap
    (rows, cols) = traceShowId . swapIfNeeded $ join (***) (flip map cs) $ (fst, snd)
    -- TODO: properly handle when either axis is flipped
    transformCoords = bimap (29 - minimum rows +) (30 - minimum cols +) . swapIfNeeded
