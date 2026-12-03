module Main (main) where

import Control.Monad (join, liftM2)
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
numSquares allowRotations pts = length . filter (uncurry makesSquare) . (join $ liftM2 (,)) $ S.toList pts
  where
    add (a, b) (c, d) = (a + c, b + d)
    rotate90Acw (a, b) = (-b, a)

    makesSquare tl@(xtl, ytl) (xtr, ytr) =
      xtr > xtl
        && (if allowRotations then (<=) else (==)) ytr ytl
        && all (`S.member` pts) [bl, br]
      where
        side = (xtr - xtl, ytr - ytl)
        bl = tl `add` rotate90Acw side
        br = bl `add` side

part1, part2 :: String -> Int
part1 = numSquares False . parse
part2 = numSquares True . parse
