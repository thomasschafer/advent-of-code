module Main (main) where

import Data.Function (on)
import Data.List (find)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)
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

pressButtons :: Maybe Int -> [Op] -> Set Int -> Set Int
pressButtons cap buttons initial =
  initial `S.union` S.fromList (filter (maybe (const True) (flip (<)) cap) . liftA2 press buttons $ S.toList initial)

rounds :: Maybe Int -> String -> [Set Int]
rounds cap = flip iterate (S.singleton 0) . pressButtons cap . map parse . words

firstMatchOn :: (a -> a -> Bool) -> [a] -> Maybe a
firstMatchOn p = (fst <$>) . find (uncurry p) . (zip <*> tail)

part1, part2 :: String -> Int
part1 = sum . (!! 3) . rounds Nothing
part2 = sum . fromJust . firstMatchOn ((==) `on` S.size) . rounds (Just 10000)
