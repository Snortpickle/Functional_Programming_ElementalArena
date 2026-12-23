module Simulation where

import AI
import Battle
import Text.Printf (printf)

-- Each pair of consecutive games swaps initiative, keeping both loadouts.
scenarios :: [Game]
scenarios = [Game ((new a) {mana=x}) ((new b) {mana=y}) s 0
            | (x,y) <- loadouts
            , a <- elements, b <- elements, a < b, s <- [A,B]]

  where
    -- Include equal starts first, then mirror unequal resources.
    levels = [40,20,60,0,30,10,50,5,55,15,45,25,35]
    loadouts = [(i,i) | i <- levels] ++
               concat [[(i,j),(j,i)] | i <- levels, j <- levels, i < j]

play :: Strategy -> Game -> Either String Game
play strategy g = case result g of
  Just _ -> Right g
  Nothing -> case strategy g of
    Nothing -> Left "Strategy did not select a move"
    Just m -> step g m >>= play strategy

summary :: [Game] -> String
summary [] = "No battles."
summary games = unlines $
  ["ELEMENTAL ARENA   /   SIMULATION REPORT", replicate 54 '-'
  ,printf "Battles: %d    Draws: %d    First mover wins: %d" n draws starters
  ,printf "Mean turns per battle: %.2f" (ratio (sum (map ply games)) n)
  ,"","Element       Played    Wins  Losses   Draws     Win %"]
  ++ map row elements
  where
    n = length games
    draws = length (filter ((== Just Draw) . result) games)
    initial g = if even (ply g) then turn g else other (turn g)
    starters = length [() | g <- games, result g == Just (Won (initial g))]
    ratio :: Int -> Int -> Double
    ratio x y = fromIntegral x / fromIntegral y
    row e = printf "%-12s %7d %7d %7d %7d %9s" (show e) total wins losses ties rate
      where
        outcomes = [(s,result g) | g <- games, s <- [A,B], element (fighter s g) == e]
        total = length outcomes
        wins = length [() | (s,Just (Won w)) <- outcomes, s==w]
        ties = length [() | (_,Just Draw) <- outcomes]
        losses = total - wins - ties
        rate = if total == 0 then "-" else printf "%.1f" (100 * ratio wins total)
