module Interface where

import Battle
import Data.List (intercalate)
import Text.Printf (printf)

type Paint = String -> String -> String
type Screen = [String]

plain, colour :: Paint
plain "48;5;239" = map (const '.')
plain ('4':'8':';':_) = map (const '#')
plain _ = id
colour c x = "\ESC[" ++ c ++ "m" ++ x ++ "\ESC[0m"

gold, ice, dim, white :: String
gold = "1;38;5;222"
ice = "1;38;5;80"
dim = "38;5;245"
white = "1;38;5;255"

tint :: Element -> String
tint Fire = "1;38;5;209"
tint Water = "1;38;5;81"
tint Earth = "1;38;5;150"
tint Lightning = "1;38;5;183"

pad :: Int -> String -> String
pad n x = take n (x ++ repeat ' ')

line :: Paint -> String
line p = p "38;5;30" ("  " ++ replicate 54 '-')

header :: Paint -> String -> Screen
header p title =
  ["  " ++ p ice "// ELEMENTAL" ++ p gold " ARENA" ++ p dim "   /   " ++ p white title,line p]

key :: Paint -> String -> String
key p x = p "1;38;5;16;48;5;80" (" " ++ x ++ " ")

home :: Paint -> Screen
home p = header p "MAIN MENU" ++
  [row "1" "Player vs AI" "4" "Battle simulator"
  ,"", row "2" "Local duel" "5" "How to play"
  ,"", row "3" "AI vs AI" "6" "Exit",line p]
  where row i a j b = "    " ++ key p i ++ "  " ++ p white (pad 23 a) ++ key p j ++ "  " ++ b

moves :: [Move]
moves = [Strike,Skill,Mend,Guard]

ability :: Element -> String
ability e = takeWhile (/=' ') (label e Skill)

roster :: Paint -> String -> Screen
roster p title = header p title ++
  ["       ELEMENT     ATK   DEF    SKILL         MP",""] ++
  ["  " ++ key p (show i) ++ "  " ++ p (tint e) (pad 12 (show e)) ++
   printf "%3d   %3d    %-12s %3d" (attack f) (defence f) (ability e) (cost e Skill)
   | (i,e) <- zip [1::Int ..] elements, let f = new e] ++
  [line p,"  " ++ p gold "+4 damage" ++ "   Fire > Earth > Lightning > Water > Fire"]

guide :: Paint -> [Screen]
guide p = [page "BASICS" 1
  [("Goal","Bring your rival to 0 HP. A starts.")
  ,("Strike","Attack minus defence. Gain 10 MP.")
  ,("Guard","Block up to 18 damage. Gain 15 MP.")
  ,("Mend","Heal 23 HP and cleanse for 20 MP.")
  ,("Limits","100 HP, 60 MP and two heals per duel.")
  ,("Draw","Double knockout or 60 turns.")],
  page "SKILLS" 2
  [("Ember","25 MP   Burn for 4 HP over 2 turns*")
  ,("Tide","25 MP   Drain up to 7 HP.")
  ,("Thorns","25 MP   Poison for 3 HP over 3 turns*")
  ,("Bolt","40 MP   Make the enemy miss one turn.")
  ,("Timing","* Damage per turn, after acting.")
  ,("Block","A full block prevents new effects.")],
  page "ADVANTAGE" 3
  [("Fire","Strong against Earth")
  ,("Earth","Strong against Lightning")
  ,("Lightning","Strong against Water")
  ,("Water","Strong against Fire")
  ,("Bonus","+4 damage on strikes and skills.")
  ,("Guard","Lasts until your next action.")]]
  where page title n rows = header p ("GUIDE   " ++ show (n::Int) ++ "/3   " ++ title)
          ++ ["   " ++ p gold (pad 12 k) ++ v | (k,v) <- rows] ++ [line p]

meter :: Paint -> String -> Int -> Int -> String
meter p tag x cap = tag ++ " " ++ p tone (replicate k ' ') ++ p "48;5;239" (replicate (14-k) ' ')
                    ++ p white (printf " %3d" x)
  where k = (14*x+cap-1) `div` cap
        tone | tag=="MP" = "48;5;75"
             | x<=25 = "48;5;203"
             | otherwise = "48;5;78"

-- A 24-character card fits a side, two spaces and the longest element.
nameLimit :: Int
nameLimit = 24 - 3 - maximum (map (length . show) elements)

board :: Paint -> (Side -> String) -> Game -> [String] -> Screen
board p name g history = header p title ++ zipWith (\x y -> "  " ++ x ++ p dim "  |  " ++ y) (card A) (card B)
  ++ [line p] ++ map ("  " ++) (reverse (take 2 history))
  where
    title = case result g of
      Nothing -> printf "TURN %02d   %s  %s" (ply g+1) (show (turn g)) (name (turn g))
      Just Draw -> "DRAW   /   " ++ show (ply g) ++ " turns"
      Just (Won w) -> "WINNER   " ++ show w ++ "  " ++ name w
    card s = [p (tint e) (pad 24 (show s ++ " " ++ name s ++ " " ++ show e))
             ,meter p "HP" (hp f) 100 ++ "   "
             ,meter p "MP" (mana f) 60 ++ "   "
             ,p gold (pad 24 (intercalate " " tags))]
      where f = fighter s g
            e = element f
            tags = ["Heal:" ++ show (heals f)] ++
                   [k ++ show n | (k,n) <- [("Burn:",burn f),("Tox:",poison f),("Block:",shield f)], n>0]
                   ++ ["STUN" | stunned f]

actions :: Paint -> Game -> Screen
actions p g = ["  " ++ item 1 Strike ++ item 2 Skill,"  " ++ item 3 Mend ++ item 4 Guard]
  where
    e = element (fighter (turn g) g)
    item :: Int -> Move -> String
    item i m = if m `elem` legal g then key p (show i) ++ " " ++ p white desc
               else p dim (" -  " ++ desc)
      where desc = pad 24 $ case m of
              Strike -> "Strike    +10 MP"
              Guard -> "Guard     +15 MP"
              Mend -> "Mend      -20 MP"
              _ -> pad 10 (ability e) ++ "-" ++ show (cost e Skill) ++ " MP"
