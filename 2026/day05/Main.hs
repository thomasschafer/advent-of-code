module Main (main) where

import Aoc ((...))
import Control.Monad (liftM2)
import Data.List.Split (splitOn)
import Data.Set (Set)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

data Op
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | ToOctal
  | Backspace
  deriving (Show)

parse :: String -> Op
parse = go . tail . init
  where
    go "oct" = ToOctal
    go "bksp" = Backspace
    go ('*' : n) = Multiply $ read n
    go ('/' : n) = Divide $ read n
    go s = case map read (splitOn "->" s) of
      [from, to] -> Replace from to
      [x] -> Append x
      _ -> error $ "Failed to parse " ++ s

press :: Op -> Int -> Int
press (Append x) n = n * 10 + x
press (Multiply x) n = n * x
press (Divide x) n = n `div` x
press (Replace x y) n = read . map (\c -> if c == xStr then yStr else c) $ show n
  where
    [xStr, yStr] = map ((\[c] -> c) . show) [x, y]
press ToOctal n = step n
  where
    step 0 = 0
    step x = (x `mod` 8) + 10 * step (x `div` 8)
press Backspace n = n `div` 10

pressButtons :: [Op] -> Set Int -> Set Int
pressButtons buttons initial =
  initial `S.union` S.fromList (liftM2 (uncurry press ... (,)) buttons $ S.toList initial)

part1 :: String -> Int
part1 = sum . (!! 3) . flip iterate (S.singleton 0) . pressButtons . map parse . words

part2 :: String -> Int
part2 s = go $ S.singleton 0
  where
    buttons = map parse $ words s

    go prev
      | S.size cur == S.size prev = sum cur
      | otherwise = go cur
      where
        cur = S.filter (< 10000) $ pressButtons buttons prev
