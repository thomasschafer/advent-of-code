module Main (main) where

import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

parse :: String -> Set (Int, Int)
parse s = S.fromList [(x, y) | (y, row) <- zip [0 ..] (lines s), (x, c) <- zip [0 ..] row, c == '#']

-- count rotation up to but not including 90 degrees anticlockwise
numSquares :: Bool -> Set (Int, Int) -> Int
numSquares allowRotations pts = sum . traceShowId $ map squaresFrom $ traceShowId ptsList
  where
    ptsList = S.toList pts

    squaresFrom (xtl, ytl) = length $ filter (\(xtr, ytr) -> xtr > xtl && ytr == ytl && (xtl, ytl + xtr - xtl) `S.member` pts && (xtr, ytl + xtr - xtl) `S.member` pts) ptsList

part1, part2 :: String -> Int
part1 = numSquares False . parse
part2 = numSquares True . parse
