module Main (main) where

import Aoc (mapTuple, toList, toTuple)
import Control.Arrow (first)
import Control.Monad (join)
import Data.Bifunctor (bimap)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.List (intercalate, partition, sortOn)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents
  print (part1 input)
  print (part2 input)

-- Represents: sum (coeff * var) = (rx, ry)
data Equation = Equation
  { coeffs :: HashMap String Rational,
    rhs :: (Rational, Rational)
  }

prune :: String -> [Equation] -> [Equation]
prune name eqns = eqnsIncluding . bfs $ S.singleton name
  where
    eqnsIncluding s = filter (any (`S.member` s) . HM.keys . coeffs) eqns
    nodesIncluding :: Set String -> Set String
    nodesIncluding = S.fromList . concatMap (HM.keys . coeffs) . eqnsIncluding

    bfs :: Set String -> Set String
    bfs cur
      | S.size nxt == S.size cur = cur
      | otherwise = bfs nxt
      where
        nxt = nodesIncluding cur

eliminate :: [Equation] -> [(String, Equation)]
eliminate = go []
  where
    go acc [] = acc
    go acc eqns = case sortOn (HM.size . coeffs) $ filter (not . HM.null . coeffs) eqns of
      [] -> acc
      (pivot@(Equation pivCos (px, py)) : rest) -> go ((v, pivot) : acc) $ map elim rest
        where
          -- we don't technically need to sort, could grab min and f, but this is simpler
          (v, cp) = head . HM.toList $ coeffs pivot

          elim e@(Equation c (ex, ey)) = case HM.lookup v c of
            Nothing -> e
            Just ce -> Equation c' (ex - f * px, ey - f * py)
              where
                f = ce / cp
                c' = HM.filter (/= 0) . HM.unionWith (+) c $ HM.map (negate . (* f)) pivCos

substitute :: [(String, Equation)] -> HashMap String (Rational, Rational)
substitute = go HM.empty
  where
    go resolved [] = resolved
    go resolved ((v, Equation c (x, y)) : rest) = go (HM.insert v val resolved) rest
      where
        ([(_, cv)], es) = partition ((== v) . fst) $ HM.toList c
        (sx, sy) = join bimap sum . unzip $ map (\(name, co) -> mapTuple (co *) (fromJust $ HM.lookup name resolved)) es
        val = mapTuple (/ cv) (x - sx, y - sy)

solve :: String -> String -> String
solve name = intercalate "," . map (show . round) . toList . fromJust . HM.lookup name . substitute . eliminate . prune name . map parse . lines
  where
    parse s = uncurry Equation . first HM.fromList $ case words s of
      [n, "is", "at", cs] -> ([(n, 1)], parsePoint cs)
      [n1, "is", d, "from", n2] -> ([(n1, 1), (n2, -1)], parsePoint d)
      [n1, "is", "between", n2, "and", n3] -> ([(n1, 2), (n2, -1), (n3, -1)], (0, 0))
      _ -> undefined
    parsePoint = toTuple . map (fromInteger . read . dropWhile (== '+')) . splitOn ","

part1, part2 :: String -> String
part1 = solve "SHOVEL"
part2 = solve "X"
