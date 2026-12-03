module Main (main) where

import Data.Set (Set)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

parse :: String -> Set (Int, Int)
parse s = S.fromList [(x, y) | (y, row) <- zip [0 ..] (lines s), (x, c) <- zip [0 ..] row, c == '#']

numSquares :: Bool -> Set (Int, Int) -> Int
numSquares allowRotations pts = sum $ map squaresFrom ptsList
  where
    ptsList = S.toList pts

    add (a, b) (c, d) = (a + c, b + d)
    rotate90Acw (a, b) = (-b, a)

    squaresFrom tl@(xtl, ytl) = length $ filter isValidTopRight ptsList
      where
        isValidTopRight (xtr, ytr) =
          xtr > xtl
            && (if allowRotations then (<=) else (==)) ytr ytl
            && bl `S.member` pts
            && br `S.member` pts
          where
            side = (xtr - xtl, ytr - ytl)
            bl = tl `add` rotate90Acw side
            br = bl `add` side

part1, part2 :: String -> Int
part1 = numSquares False . parse
part2 = numSquares True . parse
