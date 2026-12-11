module Main (main) where

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

parse :: String -> (String, Int, Int)
parse s = case map words (lines s) of
  [ ["Seed:", seed],
    ["Password", "start:", start],
    ["Password", "length:", len]
    ] -> (seed, read start, read len)
  _ -> error $ "Couldn't parse " ++ s

solve :: (String, Int, Int) -> String
solve (seed, start, len) = go 1 seed
  where
    go rnd cur
      | length cur >= start + len - 1 = take len $ drop (start - 1) cur
      | otherwise = go (rnd + 1) $ cur ++ reverse (take rnd (drop (rnd - 1) cur))

part1 :: String -> String
part1 = solve . parse

part2 :: String -> Int
part2 = undefined
