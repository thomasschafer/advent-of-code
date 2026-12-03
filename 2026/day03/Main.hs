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
parse = S.fromList . concatMap (\(i, s) -> mapMaybe (\(j, c) -> if c == '#' then Just (j, i) else Nothing) s) . zip [0 ..] . map (zip [0 ..]) . lines

-- TODO: could group by x and y and sort each sublist for easier filtering
numSquares :: Set (Int, Int) -> Int
numSquares pts = sum . traceShowId $ map squaresFrom $ traceShowId ptsList
  where
    ptsList = S.toList pts

    squaresFrom :: (Int, Int) -> Int
    squaresFrom (x, y) = length bottomRightPts
      where
        topRightCands = filter (\(x', y') -> x' > x && y' == y) ptsList
        bottomLeftCands = filter (\(x', y') -> x' == x && y' > y) ptsList
        bottomRightPts = [br | (xtr, _) <- topRightCands, (_, ybl) <- bottomLeftCands, let br = (xtr, ybl), xtr - x == ybl - y, br `S.member` pts]

part1 :: String -> Int
part1 = numSquares . parse

part2 :: String -> Int
part2 = undefined
