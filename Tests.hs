module Main where

import AI
import Battle
import Simulation
import Control.Monad (unless)
import System.Exit (die)
import Data.List (nub)

-- Reference search without pruning, used only in tests.
reference :: Side -> Int -> Game -> Int
reference s d g
  | d == 0 || result g /= Nothing = evaluate s g
  | otherwise = (if turn g == s then maximum else minimum)
                [reference s (d-1) x | (_,x) <- successors g]

bounded :: Fighter -> Bool
bounded f = and [hp f >= 0,hp f <= 100,mana f >= 0,mana f <= 60,
                 heals f >= 0, heals f <= 2,burn f >= 0,poison f >= 0]

walk :: Game -> Bool
walk g = all bounded [first g,second g] && ply g <= limit &&
  case choose 3 g of
    Nothing -> result g /= Nothing && null (legal g)
    Just m -> case step g m of
      Left _ -> False
      Right x -> turn x /= turn g && ply x == ply g + 1 && walk x

main :: IO ()
main = do
  let a = new Fire
      b = new Earth
      g = Game a b A 0
      hit m = either die pure (step g m)
      check msg ok = unless ok (die ("Failed: " ++ msg))
  fire <- hit Skill
  guard <- hit Guard
  strike <- hit Strike
  let bolt = Game (new Lightning) b A 0
      water = Game ((new Water) {hp=80}) a A 0
      weak = g {second=b {hp=1}}
      tests =
        [("element bonus", hp (second strike)==83)
        ,("burn",burn (second fire)==2 && hp (tick (second fire))==74)
        ,("mana",mana (first fire)==15 && mana (first strike)==50)
        ,("guard",shield (first guard)==18 && Guard `notElem` legal (guard {turn=A}))
        ,("full block",fmap (stunned . first) (step (guard {second=new Lightning}) Skill)==Right False)
        ,("partial block",fmap (poison . first) (step guard Skill)==Right 3)
        ,("stun",fmap legal (step bolt Skill)==Right [Recover])
        ,("drain",fmap (hp . first) (step water Skill)==Right 87)
        ,("poison",fmap (poison . first) (step (g {turn=B}) Skill)==Right 3)
        ,("cleanse",fmap first (step (g {first=a {hp=70,poison=2,burn=1}}) Mend)
           == Right (a {hp=93,mana=20,heals=1}))
        ,("illegal",step g Mend==Left "Illegal move")
        ,("no mana",Skill `notElem` legal (g {first=a {mana=0}}))
        ,("lethal",choose 3 weak==Just Strike)
        ,("turn limit",result (g {ply=limit})==Just Draw)
        ,("double KO",fmap result (step (weak {first=a {hp=1,burn=1}}) Strike)==Right (Just Draw))
        ,("initiative",and [x {turn=B}==y | (x,y) <- pairs scenarios])
        ,("scenario count",length scenarios==2028 && length (nub (take 1000 scenarios))==1000)]
      samples = take 24 scenarios
      positions = samples ++ [x | z <- samples, (_,x) <- successors z]
  mapM_ (uncurry check) tests
  putStrLn (show (length tests) ++ " rule checks passed")
  check "pruning" (all (\x -> minimax (turn x) 3 (-20000) 20000 x == reference (turn x) 3 x) positions)
  putStrLn (show (length positions) ++ " alpha-beta comparisons passed")
  check "game invariants" (all walk samples)
  putStrLn "24 complete games passed state and termination checks"
  where
    pairs (x:y:xs) = (x,y):pairs xs
    pairs _ = []
