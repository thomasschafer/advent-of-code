module Main (main) where

import Aoc (toList, toTuple)
import Data.HashMap.Strict qualified as HM
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

data Instruction
  = At String (Int, Int)
  | From String (Int, Int) String
  | Between String String String
  deriving (Show, Eq)

parse :: String -> Instruction
parse s = case words s of
  [name, "is", "at", point] -> At name $ parsePoint point
  [to, "is", dist, "from", from] -> From to (parsePoint dist) from
  [between, "is", "between", p1, "and", p2] -> Between between p1 p2
  where
    parsePoint = toTuple . map (read . dropWhile (== '+')) . splitOn ","

findShovel :: [Instruction] -> (Int, Int)
findShovel ins = snd $ go HM.empty (insContaining "SHOVEL")
  where
    insContaining name = (\xs -> if length xs == 1 then head xs else error ("oh no " ++ show name)) . traceShowId $ filter contains $ traceShowId ins
      where
        -- for now assume that we can always look up based on the first element
        contains (At n _) = n == name
        contains (From n1 _ n2) = name == n1 -- name `elem` [n1, n2]
        contains (Between n1 n2 n3) = name == n1 -- name `elem` [n1, n2, n3]
    go h (At n cs) = ((HM.insert n cs h), cs)
    go h (From to (dx, dy) from) = ((HM.insert to cs h'), cs)
      where
        cs = (fx + dx, fy + dy)
        (h', (fx, fy)) = go h $ insContaining from
    go h (Between n1 n2 n3) = ((HM.insert n1 cs h''), cs)
      where
        (h', (x2, y2)) = go h $ insContaining n2
        (h'', (x3, y3)) = go h' $ insContaining n3
        cs = ((x2 + x3) `div` 2, (y2 + y3) `div` 2)

part1 :: String -> String
part1 = printCoords . findShovel . map parse . lines
  where
    printCoords = intercalate "," . map show . toList

part2 :: String -> Int
part2 = undefined
