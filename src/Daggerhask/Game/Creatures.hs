-- | What each kind of creature is like: its strength, its name and how long
-- it takes over things. What it does with them is in "Daggerhask.Game.Monsters".
module Daggerhask.Game.Creatures
  ( Creature (..), Body (..), creature, bodyHeight, warded, hostile, nameOf, casting, chanting, riteTime, reelTime, lungeTime, wolfRetreat
  , folkId, wolfId, homeOf
  ) where

import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..), monsters)

-- | All that sets one kind of creature apart in numbers. Every field is
-- strict, so that leaving one out is an error.
data Creature = Creature
  { crName :: !String
  , crHealth :: !Float
  , crDamage :: !Float      -- ^ of a blow, before luck and the depth of the crypt
  , crArmour :: !Float      -- ^ taken off the player's chance to hit, in percent
  , crSpeed :: !Float       -- ^ metres a second
  , crHeight :: !Float      -- ^ how tall it stands, for bolts to hit
  , crWindUp :: !Float      -- ^ seconds of warning it gives before a blow lands
  , crLunge :: !Float       -- ^ metres it rushes forward just before a blow lands; see 'lungeTime'
  , crRecovery :: !Float    -- ^ seconds from a blow that lands until it hunts again
  , crGivesUp :: !Float     -- ^ how many metres off it loses the player's trail
  , crBody :: !Body
  , crSlashing, crBludgeoning, crPiercing :: !Float  -- ^ how much of each it feels: above 1 it is vulnerable
  }

-- | What a creature is made of, which decides how blows feel and sound. Only
-- silver bites on mist, which also drifts over water.
data Body = OfFlesh | OfBone | OfIron | OfMist deriving (Eq, Show)

creature :: Look -> Creature
creature l = case l of
  LRat -> rat; LSkeleton -> skeleton; LGhoul -> ghoul; LLich -> lich; LWolf -> wolf; LWraith -> wraith; LMimic -> mimic; LCaller -> gravecaller; LIronbound -> ironbound
  LElder -> folk "Elder Maerwyn"
  LVillager n -> folk (["Tobin", "Ysolde", "Garrick", "Linnet", "Corwin", "Hesper"] !! (n `mod` 6))
  LPatron n -> folk (["Hob", "Agnes", "Diccon", "Marjory", "Rafe", "Edith"] !! (n `mod` 6))
  LInnkeeper -> folk "Innkeeper"; LMerchant -> folk "Shopkeeper"; LAcolyte -> folk "Acolyte"; LEnchanter -> folk "Enchanter"

rat, skeleton, ghoul, lich, wolf, wraith, mimic, gravecaller, ironbound :: Creature
rat = Creature
  { crName = "giant rat", crHealth = 9, crDamage = 4, crArmour = 5, crSpeed = 3.4, crHeight = 1.1
  , crWindUp = 0.35, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfFlesh, crSlashing = 1, crBludgeoning = 1, crPiercing = 1 }
skeleton = Creature
  { crName = "skeletal warrior", crHealth = 24, crDamage = 8, crArmour = 15, crSpeed = 2.7, crHeight = 2.1
  , crWindUp = 0.45, crLunge = 1.2, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfBone, crSlashing = 0.8, crBludgeoning = 1.5, crPiercing = 0.5 }
ghoul = Creature
  { crName = "ghoul", crHealth = 34, crDamage = 10, crArmour = 5, crSpeed = 1.9, crHeight = 2.1
  , crWindUp = 0.65, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfFlesh, crSlashing = 1.25, crBludgeoning = 0.75, crPiercing = 1 }
-- Bones too, but inside robes. So is the gravecaller.
lich = Creature
  { crName = "Veldrane the Unburied", crHealth = 80, crDamage = 12, crArmour = 25, crSpeed = 1.8, crHeight = 2.1
  , crWindUp = 0.5, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfBone, crSlashing = 1, crBludgeoning = 1.25, crPiercing = 0.75 }
-- After a bite it darts away, before the next.
wolf = Creature
  { crName = "wolf", crHealth = 16, crDamage = 6, crArmour = 8, crSpeed = 5, crHeight = 1.1
  , crWindUp = 0.4, crLunge = 0, crRecovery = 0.4 + wolfRetreat, crGivesUp = 40
  , crBody = OfFlesh, crSlashing = 1, crBludgeoning = 1, crPiercing = 1.3 }
wraith = Creature
  { crName = "wraith", crHealth = 26, crDamage = 5, crArmour = 10, crSpeed = 2.3, crHeight = 2.1
  , crWindUp = 0.55, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfMist, crSlashing = 1, crBludgeoning = 1, crPiercing = 1 }
mimic = Creature
  { crName = "mimic", crHealth = 24, crDamage = 11, crArmour = 12, crSpeed = 2.4, crHeight = 1.2
  , crWindUp = 0.45, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfFlesh, crSlashing = 0.8, crBludgeoning = 1, crPiercing = 1.3 }
gravecaller = Creature
  { crName = "gravecaller", crHealth = 30, crDamage = 6, crArmour = 5, crSpeed = 2, crHeight = 2.1
  , crWindUp = 0.5, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfBone, crSlashing = 1, crBludgeoning = 1.25, crPiercing = 0.75 }
ironbound = Creature
  { crName = "ironbound", crHealth = 45, crDamage = 12, crArmour = 20, crSpeed = 1.7, crHeight = 2.1
  , crWindUp = 0.7, crLunge = 1.2, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfIron, crSlashing = 0.8, crBludgeoning = 1.3, crPiercing = 0.5 }

-- | Someone who means no harm, and to whom none can be done.
folk :: String -> Creature
folk name = Creature
  { crName = name, crHealth = 1000, crDamage = 0, crArmour = 0, crSpeed = 0.9, crHeight = 2.1
  , crWindUp = 0.45, crLunge = 0, crRecovery = 0.5, crGivesUp = 26
  , crBody = OfFlesh, crSlashing = 1, crBludgeoning = 1, crPiercing = 1 }

-- | How tall a creature stands now. A waiting mimic is only a heap of gold.
bodyHeight :: Mob -> Float
bodyHeight m | mbLook m == LMimic && mbState m == Calm = 0.6
             | otherwise = crHeight (creature (mbLook m))

-- | Does this creature soak up spells? An ironbound does, unless its visor is
-- open: while it reels from a blow turned aside, or is caught in ice then.
warded :: Mob -> Bool
warded m = mbLook m == LIronbound && case mbState m of Reeling _ -> False; Frozen _ -> False; _ -> True

hostile :: Look -> Bool
hostile l = l `elem` monsters

nameOf :: Look -> String
nameOf = crName . creature

-- | Seconds since a hunting lich last threw fire at someone so many metres off, or
-- until it does as a negative number. Nothing between times, or out of range.
casting :: Float -> Mob -> Maybe Float
casting d m
  | mbLook m /= LLich || mbState m /= Hunting || d <= 4 || d >= 14 = Nothing
  | t < 0.5 = Just t
  | t > every - crWindUp lich = Just (t - every)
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

-- | Seconds a lunge takes, at the end of drawing back for the blow.
lungeTime :: Float
lungeTime = 0.25

-- | Seconds a wolf spends darting away after a bite.
wolfRetreat :: Float
wolfRetreat = 1

-- | Numbers for creatures, each different from all others in its area. In a
-- crypt, they are numbered as they lie. People go by their settlement, and
-- wolves by how many random numbers had been drawn when their pack appeared.
folkId, wolfId :: Int -> Int -> Int
folkId town i = 100 * town + i
wolfId rolls k = firstWolf + 10 * rolls + k

firstWolf :: Int
firstWolf = 10000

-- | The settlement that someone on the surface belongs to.
homeOf :: Mob -> Maybe Int
homeOf m | mbId m < firstWolf = Just (mbId m `div` 100)
         | otherwise = Nothing
