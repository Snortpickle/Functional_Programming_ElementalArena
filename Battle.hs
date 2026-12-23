module Battle where

data Element = Fire | Water | Earth | Lightning deriving (Show, Eq, Enum, Bounded, Ord)
data Side = A | B deriving (Eq, Show)
data Move = Strike | Skill | Mend | Guard | Recover deriving (Eq, Show)
data Result = Won Side | Draw deriving (Eq, Show)
data Fighter = Fighter
  { element :: Element, hp :: Int, mana :: Int, attack :: Int, defence :: Int
  , burn :: Int, poison :: Int, stunned :: Bool, shield :: Int, heals :: Int
  } deriving (Eq, Show)
data Game = Game { first :: Fighter, second :: Fighter, turn :: Side, ply :: Int }
  deriving (Eq, Show)

elements :: [Element]
elements = [minBound .. maxBound]

other :: Side -> Side
other A = B
other B = A

fighter :: Side -> Game -> Fighter
fighter A = first
fighter B = second

new :: Element -> Fighter
new e = Fighter e 100 40 atk def 0 0 False 0 2
  where (atk,def) = case e of
          Fire -> (19,3)
          Water -> (17,5)
          Earth -> (16,6)
          Lightning -> (18,4)

limit :: Int
limit = 60

result :: Game -> Maybe Result
result g
  | hp (first g) <= 0 && hp (second g) <= 0 = Just Draw
  | hp (first g) <= 0 = Just (Won B)
  | hp (second g) <= 0 = Just (Won A)
  | ply g >= limit = Just Draw
  | otherwise = Nothing

strong :: Element -> Element -> Bool
strong a b = (a,b) `elem` [(Fire,Earth),(Earth,Lightning),(Lightning,Water),(Water,Fire)]

cost :: Element -> Move -> Int
cost Lightning Skill = 40
cost _ Skill = 25
cost _ Mend = 20
cost _ _ = 0

label :: Element -> Move -> String
label e Skill = case e of
  Fire -> "Ember / burn 4 x 2"
  Water -> "Tide / drain 7 HP"
  Earth -> "Thorns / poison 3 x 3"
  Lightning -> "Bolt / stun 1 turn"
label _ Strike = "Strike / +10 MP"
label _ Guard = "Guard / block 18, +15 MP"
label _ Mend = "Mend / +23 HP, cleanse"
label _ Recover = "Miss turn / recover from stun"

legal :: Game -> [Move]
legal g
  | result g /= Nothing = []
  | stunned me = [Recover]
  | otherwise = filter valid [Strike,Skill,Mend,Guard]
  where
    me = fighter (turn g) g
    valid m = mana me >= cost (element me) m && case m of
      Mend -> hp me < 100 && heals me > 0
      Guard -> shield me == 0
      _ -> True

-- Damage over time is resolved after the affected fighter acts.
tick :: Fighter -> Fighter
tick f = f { hp = max 0 (hp f - damage), burn = dec (burn f), poison = dec (poison f) }
  where
    dec n = max 0 (n-1)
    damage = (if burn f > 0 then 4 else 0) + (if poison f > 0 then 3 else 0)

act :: Move -> Fighter -> Fighter -> (Fighter,Fighter)
act m f foe = case m of
  Recover -> (me {stunned=False},foe)
  Guard -> ((charge 15) {shield=18},foe)
  Mend -> (me {hp=min 100 (hp me+23),burn=0,poison=0,heals=heals me-1},foe)
  Strike -> (charge 10,hit 0)
  Skill -> case e of
    Fire -> (me, inflict (\x -> x {burn=2}) 5)
    Water -> (me {hp=min 100 (hp me + min 7 dealt)}, target)
      where target = hit 6
            dealt = hp foe - hp target
    Earth -> (me, inflict (\x -> x {poison=3}) 6)
    Lightning -> (me, inflict (\x -> x {stunned=True}) 0)
  where
    e = element f
    me = f {mana=mana f - cost e m, shield=0}
    charge n = me {mana=min 60 (mana me+n)}
    bonus = if strong e (element foe) then 4 else 0
    hit extra = foe {hp=max 0 (hp foe - dmg), shield=0}
      where dmg = max 0 (attack f + bonus + extra - defence foe - shield foe)
    inflict effect extra = let x = hit extra in if hp x < hp foe then effect x else x

step :: Game -> Move -> Either String Game
step g m
  | m `notElem` legal g = Left "Illegal move"
  | otherwise = Right $ case s of
      A -> Game (tick me) foe B n
      B -> Game foe (tick me) A n
  where
    s = turn g
    n = ply g + 1
    (me,foe) = act m (fighter s g) (fighter (other s) g)

successors :: Game -> [(Move,Game)]
successors g = [(m,next) | m <- legal g, Right next <- [step g m]]
