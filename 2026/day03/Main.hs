module Main (main) where

import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

parse :: String -> Set (Int, Int)
parse s = S.fromList [(x, y) | (y, row) <- zip [0 ..] (lines s), (x, c) <- zip [0 ..] row, c == '#']

numSquares :: Bool -> Set (Int, Int) -> Int
numSquares allowRotations pts = sum . traceShowId $ map squaresFrom $ traceShowId ptsList
  where
    ptsList = S.toList pts

    squaresFrom tl@(xtl, ytl) = length $ filter isValidTopRight ptsList
      where
        isValidTopRight tr@(xtr, ytr) = xtr > xtl && ytr (if allowRotations then (<=) else (==)) ytl && bl `S.member` pts && br `S.member` pts
          where
            side = (xtr - xtl, ytr - ytl)

            add (a, b) (c, d) = (a + c, b + d)
            rotate90Acw (a, b) = (-b, a)
            bl@(xbl, ybl) = tl `add` rotate90Acw side
            br@(xbr, ybr) = bl `add` side

part1, part2 :: String -> Int
part1 = numSquares False . parse
part2 = numSquares True . parse
