-- | What each kind of creature is like: its strength, its name and how long
-- it takes over things.
module Daggerhask.Game.Creatures
  ( maxHealthOf, damageOf, speedOf, armourOf, bodyHeight, hostile, nameOf, windUp, casting, chanting, riteTime
  , reelTime, wolfRetreat
  ) where

import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..), monsters)

maxHealthOf, damageOf, speedOf, armourOf :: Look -> Float
maxHealthOf l = case l of LRat -> 9; LSkeleton -> 24; LGhoul -> 34; LLich -> 80; LWolf -> 16; LWraith -> 26; LMimic -> 24; LCaller -> 30; LIronbound -> 45; _ -> 1000
damageOf l = case l of LRat -> 4; LSkeleton -> 8; LGhoul -> 10; LLich -> 12; LWolf -> 6; LWraith -> 5; LMimic -> 11; LCaller -> 6; LIronbound -> 12; _ -> 0
speedOf l = case l of LRat -> 3.4; LSkeleton -> 2.7; LGhoul -> 1.9; LLich -> 1.8; LWolf -> 5; LWraith -> 2.3; LMimic -> 2.4; LCaller -> 2; LIronbound -> 1.7; _ -> 0.9
armourOf l = case l of LRat -> 5; LSkeleton -> 15; LGhoul -> 5; LLich -> 25; LWolf -> 8; LWraith -> 10; LMimic -> 12; LCaller -> 5; LIronbound -> 20; _ -> 0

-- | How tall a creature stands, for bolts to hit.
bodyHeight :: Mob -> Float
bodyHeight m = case mbLook m of
  LRat -> 1.1
  LWolf -> 1.1
  LMimic -> if mbState m == Calm then 0.6 else 1.2
  _ -> 2.1

hostile :: Look -> Bool
hostile l = l `elem` monsters

nameOf :: Look -> String
nameOf l = case l of
  LRat -> "giant rat"; LSkeleton -> "skeletal warrior"; LGhoul -> "ghoul"; LLich -> "Veldrane the Unburied"
  LWolf -> "wolf"; LWraith -> "wraith"; LMimic -> "mimic"; LCaller -> "gravecaller"; LIronbound -> "ironbound"
  LElder -> "Elder Maerwyn"
  LVillager n -> ["Tobin", "Ysolde", "Garrick", "Linnet", "Corwin", "Hesper"] !! (n `mod` 6)
  LPatron n -> ["Hob", "Agnes", "Diccon", "Marjory", "Rafe", "Edith"] !! (n `mod` 6)
  LInnkeeper -> "Innkeeper"; LMerchant -> "Shopkeeper"; LAcolyte -> "Acolyte"

-- | Seconds of warning a creature gives before a blow lands.
windUp :: Look -> Float
windUp l = case l of LRat -> 0.35; LWolf -> 0.4; LGhoul -> 0.65; LWraith -> 0.55; LLich -> 0.5; LCaller -> 0.5; LIronbound -> 0.7; _ -> 0.45

-- | Seconds since a hunting lich last threw fire at someone so many metres off, or
-- until it does as a negative number. Nothing between times, or out of range.
casting :: Float -> Mob -> Maybe Float
casting d m
  | mbLook m /= LLich || mbState m /= Hunting || d <= 4 || d >= 14 = Nothing
  | t < 0.5 = Just t
  | t > every - windUp LLich = Just (t - every)
  | otherwise = Nothing
  where
    every = 2.6
    t = fracOf (mbAnim m / every) * every

-- | Whether a gravecaller so many metres off keeps its distance, and chants. It
-- backs away from anyone closer.
chanting :: Float -> Mob -> Bool
chanting d m = mbLook m == LCaller && mbState m == Hunting && d >= 5 && d < 9

-- | Seconds a gravecaller takes to raise the dead.
riteTime :: Float
riteTime = 0.9

-- | Seconds a creature is off balance after its blow is turned aside.
reelTime :: Float
reelTime = 1.1

-- | Seconds a wolf spends darting away after a bite.
wolfRetreat :: Float
wolfRetreat = 1
