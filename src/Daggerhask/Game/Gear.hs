-- | Weapons and armour: what they are called, cost and do.
module Daggerhask.Game.Gear
  ( DamageType (..), damageType, weakness, weaponBite, weaponPower, baseDamage, weaponStats, carried, wield, ready
  , armourLets, weaponName, armourName, weaponPrice, armourPrice
  ) where

import Data.Char (toLower)

import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..), Material (..), Weapon (..), WeaponKind (..), weaponMake)

data DamageType = Slashing | Bludgeoning | Piercing deriving (Eq, Show, Enum, Bounded)

damageType :: Weapon -> DamageType
damageType w = case fst (weaponMake w) of Sword -> Slashing; Mace -> Bludgeoning; Dagger -> Piercing

-- | How much of a type of damage a creature feels: above 1 it is vulnerable.
weakness :: DamageType -> Look -> Float
weakness t l = case (l, t) of
  (LSkeleton, Slashing) -> 0.8; (LSkeleton, Bludgeoning) -> 1.5; (LSkeleton, Piercing) -> 0.5
  -- Bones too, but inside robes.
  (LLich, Bludgeoning) -> 1.25; (LLich, Piercing) -> 0.75
  (LCaller, Bludgeoning) -> 1.25; (LCaller, Piercing) -> 0.75
  (LGhoul, Slashing) -> 1.25; (LGhoul, Bludgeoning) -> 0.75
  (LWolf, Piercing) -> 1.3
  (LMimic, Piercing) -> 1.3; (LMimic, Slashing) -> 0.8
  (LIronbound, Slashing) -> 0.8; (LIronbound, Bludgeoning) -> 1.3; (LIronbound, Piercing) -> 0.5
  _ -> 1

-- | A weapon's multiplier against a creature, and what the player notices.
weaponBite :: Weapon -> Mob -> (Float, Maybe String)
weaponBite w m
  | l == LWraith && material /= Silver = (0.3 * weak, Just ("Your " ++ kind ++ " passes through it like smoke."))
  | Frozen _ <- mbState m, damageType w == Bludgeoning = (1.5 * weak, Just ("The ice cracks under your " ++ kind ++ "."))
  | weak < 1 = (weak, Just (if l `elem` [LSkeleton, LLich, LCaller] then "Your " ++ kind ++ " glances off the bone." else if l == LIronbound then "Your " ++ kind ++ " skids off the iron." else "Your " ++ kind ++ " does it little harm."))
  | weak > 1 = (weak, Just (if l == LIronbound then "The iron buckles under your " ++ kind ++ "." else if damageType w == Bludgeoning then "Bones crack under your " ++ kind ++ "." else "Your " ++ kind ++ " bites deep."))
  | otherwise = (1, Nothing)
  where
    l = mbLook m
    (k, material) = weaponMake w
    kind = map toLower (show k)
    weak = weakness (damageType w) l

-- | Damage multiplier of a weapon. Maces are slow and heavy, daggers quick
-- and light; see 'swingTime'.
weaponPower :: Weapon -> Float
weaponPower w = heft * quality
  where
    (kind, material) = weaponMake w
    heft = case kind of Sword -> 1; Mace -> 1.15; Dagger -> 0.75
    quality = case material of Iron -> 1; Steel -> 1.25; Silver -> 1.6

-- | Damage of a blow before power and skill: the least, and the spread.
baseDamage :: (Float, Float)
baseDamage = (4, 7)

-- | Damage type and range, for menus.
weaponStats :: Weapon -> String
weaponStats w = map toLower (show (damageType w)) ++ " " ++ show (scaled least) ++ "-" ++ show (scaled (least + spread))
  where
    (least, spread) = baseDamage
    scaled x = round (x * weaponPower w) :: Int

-- | Every weapon the player has, in the order they are numbered.
carried :: Player -> [Weapon]
carried p = plPack p ++ [ plWeapon p | plWeapon p `notElem` plPack p ]

-- | Take a weapon in hand, adding it to the pack if it is new. Any swing of
-- the last one is abandoned.
wield :: Weapon -> Game -> Game
wield w g = onPlayer (\p -> p { plWeapon = w, plPack = carried p ++ [ w | w `notElem` carried p ] }) g { gSwing = Nothing, gFlow = noFlow }

-- | Switch to the weapon with some number, if there is one.
ready :: Int -> Game -> Game
ready n g = case drop (n - 1) (carried (gPlayer g)) of
  w : _ | n > 0, w /= plWeapon (gPlayer g) -> say ("You ready the " ++ map toLower (weaponName w) ++ ".") (wield w g)
  _ -> g

-- | The share of damage armour lets through.
armourLets :: Armour -> Float
armourLets a = case a of Clothes -> 1; Leather -> 0.85; Chain -> 0.7; Plate -> 0.55

weaponName :: Weapon -> String
weaponName w = show material ++ " " ++ (case kind of Sword -> "longsword"; Mace -> "mace"; Dagger -> "dagger")
  where (kind, material) = weaponMake w

armourName :: Armour -> String
armourName a = case a of Clothes -> "Travelling clothes"; Leather -> "Leather armour"; Chain -> "Chain mail"; Plate -> "Plate armour"

weaponPrice :: Weapon -> Int
weaponPrice w = case w of
  IronSword -> 10; SteelSword -> 70; SilverSword -> 180
  IronMace -> 15; SteelMace -> 80; SilverMace -> 200
  IronDagger -> 8; SteelDagger -> 50; SilverDagger -> 130

armourPrice :: Armour -> Int
armourPrice a = case a of Clothes -> 5; Leather -> 45; Chain -> 120; Plate -> 260
