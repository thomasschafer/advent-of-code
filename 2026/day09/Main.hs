module Main (main) where

import Debug.Trace (traceShowId)

main :: IO ()
main = do
  input <- getContents
  print (part1 input)

-- When you start part 2, uncomment the next line.
-- print (part2 input)

time :: Int -> Int -> Char -> Int
time row col c = t c * (1 + row + 1000 * col)
  where
    t '|' = 2
    t '-' = 3
    t 'F' = 5
    t '7' = 7
    t 'L' = 11
    t 'J' = 13
    t '#' = 0
    t '.' = 0
    t c = error $ "Unexpected " ++ [c]

-- handle corners, horizontal/vertical
deduce :: [[Char]] -> [[Char]]
deduce board = go board
  where
    numRows = length board
    numCols = length $ head board

    go old
      | old == new = new
      | otherwise = deduce new
      where
        new = [[update i j char | (j, char) <- zip [0 ..] row] | (i, row) <- zip [0 ..] old]

        update i j '.'
          | aboveBlocked && leftBlocked
              || below `is` goingUp && right `is` goingLeft =
              'F'
          | belowBlocked && rightBlocked
              || left `is` goingRight && above `is` goingDown =
              'J'
          | aboveBlocked && rightBlocked
              || left `is` goingRight && below `is` goingUp =
              '7'
          | belowBlocked && leftBlocked
              || right `is` goingLeft && above `is` goingDown =
              'L'
          | aboveBlocked && belowBlocked
              || left `is` goingRight && right `is` goingLeft =
              '-'
          | leftBlocked && rightBlocked
              || above `is` goingDown && below `is` goingUp =
              '|'
          where
            is = flip $ maybe False . flip elem
            above = get (i - 1) j
            below = get (i + 1) j
            left = get i (j - 1)
            right = get i (j + 1)
            goingUp = "JL|"
            goingLeft = "7J-"
            goingDown = "7F|"
            goingRight = "FL-"
            aboveBlocked = maybe True (`elem` "JL-#") above
            belowBlocked = maybe True (`elem` "F7-#") below
            leftBlocked = maybe True (`elem` "7J|#") left
            rightBlocked = maybe True (`elem` "FL|#") right
        update _ _ c = c

        get i j
          | i < 0 || i >= numRows || j < 0 || j >= numCols = Nothing
          | otherwise = Just $ old !! i !! j

timeToPrint :: [[Char]] -> Int
timeToPrint board = sum [time row col c | (row, r) <- zip [0 ..] board, (col, c) <- zip [0 ..] r]

part1 :: String -> Int
part1 = timeToPrint . deduce . lines

part2 :: String -> Int
part2 = undefined
