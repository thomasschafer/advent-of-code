module Main (main) where

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

toInts :: Char -> Int
toInts 'r' = 0
toInts 'o' = 1
toInts 'y' = 2
toInts 'g' = 3
toInts 'b' = 4
toInts 'v' = 5

part1 :: String -> Int
part1 = foldl update 0 . map toInts . (\[l] -> l) . lines
  where
    update pos next =
      pos + (next - posAdj) + (if next <= posAdj then 6 else 0)
      where
        posAdj = pos `mod` 6

part2 :: String -> Int
part2 = undefined
