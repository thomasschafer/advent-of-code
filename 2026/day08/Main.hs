module Main (main) where

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

parse :: String -> (String, Int, Int)
parse s = case map words (lines s) of
  [ ["Seed:", seed],
    ["Password", "start:", start],
    ["Password", "length:", len]
    ] -> (seed, read start, read len)
  _ -> error $ "Couldn't parse " ++ s

solve :: Int -> String -> String
solve offset s = map charAt [start .. start + len - 1]
  where
    (seed, start', len) = parse s
    ls = length seed
    start = start' + offset

    charAt :: Int -> Char
    charAt i
      | i <= length seed = seed !! (i - 1)
      | otherwise = charAt $ 2 * k - 1 - (i - (l - k + 1))
      where
        k = ceiling $ (-1 + sqrt (1 - 4 * 2 * (fromIntegral ls - fromIntegral i))) / 2
        l = ls + (k * (k + 1)) `div` 2

part1, part2 :: String -> String
part1 = solve 0
part2 = solve 100000000000000
