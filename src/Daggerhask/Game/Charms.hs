-- | Enchantments that weapons hold, rings, and where both are sold.
module Daggerhask.Game.Charms
  ( enchantName, enchantLine, enchantPrice, enchantCharge, charmOn, atWork, drain, imbue, recharge, rechargePrice
  , flameHeat, riposteForce, poiseTime
  , ringName, ringLine, ringPrice, wears, fingers, tryRing, gainRing, relightPrice, longStep, lastBreath, breathReach, breathReel
  , enchantsSold, ringsSold
  ) where

import Data.Char (toLower)
import qualified Data.Map.Strict as M

import Daggerhask.Game.Gear
import Daggerhask.Game.State
import Daggerhask.Province
import Daggerhask.Sprites (Weapon)

enchantName :: Enchantment -> String
enchantName = show

-- | What it does, for menus.
enchantLine :: Enchantment -> String
enchantLine e = case e of
  Flame -> "burns with every hit"
  Reaping -> "sweeps hit all in full"
  Riposte -> "timed blocks double a blow"

enchantPrice :: Enchantment -> Int
enchantPrice e = case e of Flame -> 1200; Reaping -> 1100; Riposte -> 900

-- | How many times a fresh one works. Each only spends itself when it does
-- something: with every hit, with every sweep that catches more than one, and
-- with every doubled blow.
enchantCharge :: Enchantment -> Int
enchantCharge e = case e of Flame -> 100; Reaping -> 25; Riposte -> 20

charmOn :: Player -> Weapon -> Maybe Charm
charmOn p w = M.lookup w (plCharms p)

-- | The enchantment on the weapon in hand, unless it is spent.
atWork :: Player -> Maybe Enchantment
atWork p = case charmOn p (plWeapon p) of
  Just c | chLeft c > 0 -> Just (chKind c)
  _ -> Nothing

-- | Use up some of the enchantment on the weapon in hand.
drain :: Int -> Game -> Game
drain n g = case charmOn p w of
  Just c | n > 0, chLeft c > 0 ->
    let left = max 0 (chLeft c - n)
    in (if left == 0 then say ("The " ++ enchantName (chKind c) ++ " in your " ++ map toLower (weaponName w) ++ " is spent.") else id)
         (onPlayer (\q -> q { plCharms = M.insert w c { chLeft = left } (plCharms q) }) g)
  _ -> g
  where p = gPlayer g; w = plWeapon p

-- | Put a fresh enchantment on the weapon in hand, in place of any other.
imbue :: Enchantment -> Game -> Game
imbue e = onPlayer (\p -> p { plCharms = M.insert (plWeapon p) (Charm e (enchantCharge e)) (plCharms p) })

recharge :: [Weapon] -> Game -> Game
recharge ws = onPlayer (\p -> p { plCharms = M.mapWithKey (\w c -> if w `elem` ws then c { chLeft = enchantCharge (chKind c) } else c) (plCharms p) })

-- | By how much of it is gone. A whole one costs half of what the enchantment did.
rechargePrice :: Charm -> Int
rechargePrice c = ceiling (fromIntegral (enchantPrice (chKind c) * (full - chLeft c)) / (2 * fromIntegral full) :: Float)
  where full = enchantCharge (chKind c)

-- | The harm that Flame adds to a hit with a longsword. Slower weapons burn
-- more with each hit, and quicker ones less.
flameHeat :: Float
flameHeat = 6

-- | How many times as hard a riposte hits, and how many seconds after a
-- perfectly timed block it can be made.
riposteForce, poiseTime :: Float
riposteForce = 2
poiseTime = 3

ringName :: Ring -> String
ringName r = case r of LongStep -> "Long Step"; Feather -> "Feather"; Bulwark -> "Bulwark"; LastBreath -> "Last Breath"

-- | What it does, for menus.
ringLine :: Ring -> String
ringLine r = case r of
  LongStep -> "blink 3 m further"
  Feather -> "falls and plates spare you"
  Bulwark -> "blocks tire you half as much"
  LastBreath -> "outlive one killing blow"

ringPrice :: Ring -> Int
ringPrice r = case r of LongStep -> 900; Feather -> 700; Bulwark -> 800; LastBreath -> 1500

-- | Is this ring on a finger, and doing its work?
wears :: Ring -> Player -> Bool
wears r p = r `elem` plWorn p && not (r == LastBreath && plDim p)

-- | How many rings can be worn at once.
fingers :: Int
fingers = 2

-- | Put on the ring with some number, or take it off.
tryRing :: Int -> Game -> Game
tryRing n g = case drop (n - 1) (plRings p) of
  r : _ | n < 1 -> g
        | r `elem` plWorn p -> say ("You take off the ring of " ++ ringName r ++ ".") (wearing (filter (/= r) (plWorn p)))
        | length (plWorn p) >= fingers -> say "You already wear two. Take one off first." g
        | otherwise -> say ("You put on the ring of " ++ ringName r ++ ".") (wearing (plWorn p ++ [r]))
  [] -> g
  where
    p = gPlayer g
    wearing rs = onPlayer (\q -> q { plWorn = rs }) g

-- | A new ring goes on a finger if one is free.
gainRing :: Ring -> Game -> Game
gainRing r g
  | length (plWorn (gPlayer g)) < fingers = say ("You put on the ring of " ++ ringName r ++ ".") (onPlayer (\p -> p { plWorn = plWorn p ++ [r] }) g')
  | otherwise = say ("You pocket the ring of " ++ ringName r ++ ".") g'
  where g' = onPlayer (\p -> p { plRings = plRings p ++ [r] }) g

-- | What a chapel asks to light a ring of Last Breath again.
relightPrice :: Int
relightPrice = 250

-- | Metres that a ring of Long Step adds to a blink.
longStep :: Float
longStep = 3

-- | The share of full health that a ring of Last Breath leaves its wearer.
lastBreath :: Float
lastBreath = 0.5

-- | How many metres round its wearer it throws everyone back, and for how many
-- seconds they reel. In a crowd, health alone would only put off the end.
breathReach, breathReel :: Float
breathReach = 5
breathReel = 2

-- | The enchantments sold in a settlement. The city's enchanter knows them all,
-- and the others two each.
enchantsSold :: Town -> [Enchantment]
enchantsSold t = case shelf t of
  Nothing -> []
  Just k -> [ e | e <- [minBound .. maxBound], tnKind t == City || fromEnum e /= k `mod` 3 ]

-- | The rings sold in a settlement: two in each place, and not the same two in
-- neighbouring entries of the list, so that every ring is sold somewhere.
ringsSold :: Town -> [Ring]
ringsSold t = case shelf t of
  Nothing -> []
  Just k -> [ r | r <- [minBound .. maxBound], (fromEnum r - k) `mod` 4 < 2 ]

-- | A place's number among those that have an enchanter.
shelf :: Town -> Maybe Int
shelf t = lookup (tnId t) (zip (map tnId (filter hasEnchanter towns)) [0 ..])
