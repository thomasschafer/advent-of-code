{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module Main (main) where

import Aoc (setAt2d, withIndices2d)
import Control.Monad ((<=<))
import Data.Bifunctor (bimap)
import Data.Maybe (fromJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

flattenWithCoords :: [[a]] -> [((Int, Int), a)]
flattenWithCoords b = [((i, j), char) | (i, row) <- zip [0 ..] b, (j, char) <- zip [0 ..] row]

time :: (Int, Int) -> Char -> Int
time (row, col) c = t c * (1 + row + 1000 * col)
  where
    t '|' = 2
    t '-' = 3
    t 'F' = 5
    t '7' = 7
    t 'L' = 11
    t 'J' = 13
    t '#' = 0
    t '.' = 0
    t char = error $ "Unexpected " ++ [char]

completePathLen :: [[Char]] -> Int
completePathLen board = numRows * numCols - numObstrs
  where
    numRows = length board
    numCols = length $ head board
    numObstrs = length . filter (== '#') $ concat board

neighbors :: Char -> [(Int, Int)]
neighbors '|' = [(-1, 0), (1, 0)]
neighbors '-' = [(0, -1), (0, 1)]
neighbors 'F' = [(1, 0), (0, 1)]
neighbors '7' = [(1, 0), (0, -1)]
neighbors 'L' = [(-1, 0), (0, 1)]
neighbors 'J' = [(-1, 0), (0, -1)]
neighbors _ = []

get :: Int -> Int -> ([[a]], Int, Int) -> Maybe a
get i j (b, numRows, numCols)
  | i < 0 || i >= numRows || j < 0 || j >= numCols = Nothing
  | otherwise = Just $ b !! i !! j

hasCycles :: [[Char]] -> Bool
hasCycles board = go S.empty (map fst $ flattenWithCoords board)
  where
    numRows = length board
    numCols = length $ head board

    go :: Set (Int, Int) -> [(Int, Int)] -> Bool
    go _ [] = False
    go seen (cur@(r, c) : rest)
      | cur `S.member` seen = go seen rest
      | otherwise = if hasCycle then True else go (seen `S.union` path) rest
      where
        (hasCycle, path) = goFrom (r, c)

    goFrom :: (Int, Int) -> (Bool, Set (Int, Int))
    goFrom start = goFrom' S.empty start
      where
        desired = completePathLen board

        goFrom' :: Set (Int, Int) -> (Int, Int) -> (Bool, Set (Int, Int))
        goFrom' path (r, c) = case nxt of
          Just n ->
            let path' = S.insert n path
             in if n == start then (S.size path' < desired, path') else goFrom' path' n
          Nothing -> (False, path)
          where
            nxt =
              listToMaybe
                . filter (\n -> isValid n && n `S.notMember` path && (S.size path > 1 || n /= start))
                . map (bimap (r +) (c +))
                $ neighbors (board !! r !! c)
            isValid pos = ((`elem` "|-F7LJ") <$> uncurry get pos (board, numRows, numCols)) == Just True

deduce :: Bool -> [[Char]] -> [[Char]]
deduce complete board = (if complete then fromJust . cmp else id) . fromJust $ fill board
  where
    numRows = length board
    numCols = length $ head board

    is = flip $ maybe False . flip elem
    isEdgeOr = flip $ maybe True . flip elem

    goingUp = "JL|"
    goingLeft = "7J-"
    goingDown = "7F|"
    goingRight = "FL-"

    update i j '.' cur
      | length (filter id [aboveBlocked, belowBlocked, leftBlocked, rightBlocked]) > 2
          || length (filter id [below `is` goingUp, above `is` goingDown, left `is` goingRight, right `is` goingLeft]) > 2 =
          Nothing
      | aboveBlocked && leftBlocked
          || below `is` goingUp && right `is` goingLeft =
          Just 'F'
      | aboveBlocked && rightBlocked
          || left `is` goingRight && below `is` goingUp =
          Just '7'
      | belowBlocked && leftBlocked
          || right `is` goingLeft && above `is` goingDown =
          Just 'L'
      | belowBlocked && rightBlocked
          || left `is` goingRight && above `is` goingDown =
          Just 'J'
      | aboveBlocked && belowBlocked
          || left `is` goingRight && right `is` goingLeft =
          Just '-'
      | leftBlocked && rightBlocked
          || above `is` goingDown && below `is` goingUp =
          Just '|'
      where
        cur' = (cur, numRows, numCols)
        above = get (i - 1) j cur'
        below = get (i + 1) j cur'
        left = get i (j - 1) cur'
        right = get i (j + 1) cur'
        aboveBlocked = above `isEdgeOr` "JL-#"
        belowBlocked = below `isEdgeOr` "F7-#"
        leftBlocked = left `isEdgeOr` "7J|#"
        rightBlocked = right `isEdgeOr` "FL|#"
    update _ _ c _ = Just c

    fill :: [[Char]] -> Maybe [[Char]]
    fill old =
      (\n -> if n == old then if hasCycles n then Nothing else Just n else fill n)
        =<< go old (flattenWithCoords old)
      where
        go cur [] = Just cur
        go cur (((i, j), char) : rest) = (flip go rest . (\n -> if n == char then cur else setAt2d (i, j) n cur)) =<< update i j char cur

    candidates b (r, c) =
      concat
        [ ['|' | not (left `is` goingRight || right `is` goingLeft || aboveBlocked || belowBlocked)],
          ['-' | not (above `is` goingDown || below `is` goingUp || leftBlocked || rightBlocked)],
          ['F' | not (above `is` goingDown || left `is` goingRight || belowBlocked || rightBlocked)],
          ['7' | not (above `is` goingDown || right `is` goingLeft || leftBlocked || belowBlocked)],
          ['L' | not (left `is` goingRight || below `is` goingUp || aboveBlocked || rightBlocked)],
          ['J' | not (below `is` goingUp || right `is` goingLeft || leftBlocked || aboveBlocked)]
        ]
      where
        old' = (b, numRows, numCols)
        above = get (r - 1) c old'
        below = get (r + 1) c old'
        left = get r (c - 1) old'
        right = get r (c + 1) old'
        aboveBlocked = maybe True (`elem` "JL-#") above
        belowBlocked = maybe True (`elem` "F7-#") below
        leftBlocked = maybe True (`elem` "7J|#") left
        rightBlocked = maybe True (`elem` "FL|#") right

    cmp :: [[Char]] -> Maybe [[Char]]
    cmp old = case [(length cs, p, cs) | (p, '.') <- flattenWithCoords old, let cs = candidates old p] of
      [] -> Just old
      options ->
        let (_, p, cs) = minimum options
         in listToMaybe $ mapMaybe (cmp <=< fill . flip (setAt2d p) old) cs

timeToPrint :: [[Char]] -> Int
timeToPrint = sum . map (uncurry time) . withIndices2d

part1, part2 :: String -> Int
part1 = timeToPrint . deduce False . lines
part2 = timeToPrint . deduce True . lines
