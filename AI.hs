module AI where

import Battle
import Data.List (maximumBy)
import Data.Ord (comparing)

type Strategy = Game -> Maybe Move

value :: Fighter -> Int
value f = 10 * hp f + mana f + 14 * heals f + 5 * shield f
          - 28 * burn f - 20 * poison f - if stunned f then 155 else 0

evaluate :: Side -> Game -> Int
evaluate side g = case result g of
  Just Draw -> 0
  Just (Won who) -> if side == who then 10000 - ply g else ply g - 10000
  Nothing -> value (fighter side g) - value (fighter (other side) g)

-- The root player maximises the score; the opponent minimises it.
minimax :: Side -> Int -> Int -> Int -> Game -> Int
minimax side depth alpha beta g
  | depth <= 0 || result g /= Nothing = evaluate side g
  | otherwise = search alpha beta (map snd (successors g))
  where
    maximise = turn g == side
    search a b [] = if maximise then a else b
    search a b (x:xs)
      | maximise = if v >= b then v else search (max a v) b xs
      | otherwise = if v <= a then v else search a (min b v) xs
      where v = minimax side (depth-1) a b x

choose :: Int -> Strategy
choose depth g = case successors g of
  [] -> Nothing
  xs -> Just . fst $ maximumBy (comparing score) (reverse xs)
  where score = minimax (turn g) (depth-1) (-20000) 20000 . snd
