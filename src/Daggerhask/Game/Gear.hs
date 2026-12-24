-- | Weapons and armour: what they are called, cost and do.
module Daggerhask.Game.Gear
  ( DamageType (..), damageType, weaponSkill, practiseWeapon, weakness, weaponBite, weaponPower, baseDamage, weaponStats, carried, wield, ready
  , armourLets, weaponName, armourName, weaponPrice, armourPrice
  ) where

import Data.Char (toLower)

import Daggerhask.Game.Creatures
import Daggerhask.Game.State
import Daggerhask.Sprites (Look, Material (..), Weapon (..), WeaponKind (..), weaponMake)

data DamageType = Slashing | Bludgeoning | Piercing deriving (Eq, Show, Enum, Bounded)

damageType :: Weapon -> DamageType
damageType w = case fst (weaponMake w) of Sword -> Slashing; Mace -> Bludgeoning; Dagger -> Piercing

-- | How skilled the player is with a weapon. Each type of damage has a skill.
weaponSkill :: Weapon -> Player -> Float
weaponSkill w = case damageType w of Slashing -> plSlashing; Bludgeoning -> plBludgeoning; Piercing -> plStabbing

practiseWeapon :: Weapon -> Float -> Game -> Game
practiseWeapon w = practise (weaponSkill w) $ case damageType w of
  Slashing -> \v p -> p { plSlashing = v }
  Bludgeoning -> \v p -> p { plBludgeoning = v }
  Piercing -> \v p -> p { plStabbing = v }

-- | How much of a type of damage a creature feels: above 1 it is vulnerable.
weakness :: DamageType -> Look -> Float
weakness t l = (case t of Slashing -> crSlashing; Bludgeoning -> crBludgeoning; Piercing -> crPiercing) (creature l)

-- | A weapon's multiplier against a creature, and what the player notices.
weaponBite :: Weapon -> Mob -> (Float, Maybe String)
weaponBite w m
  | body == OfMist && material /= Silver = (0.3 * weak, Just ("Your " ++ kind ++ " passes through it like smoke."))
  | Frozen _ <- mbState m, blunt = (1.5 * weak, Just ("The ice cracks under your " ++ kind ++ "."))
  | weak < 1 = (weak, Just (case body of OfBone -> "Your " ++ kind ++ " glances off the bone."; OfIron -> "Your " ++ kind ++ " skids off the iron."; _ -> "Your " ++ kind ++ " does it little harm."))
  | weak > 1 = (weak, Just (if body == OfIron then "The iron buckles under your " ++ kind ++ "." else if blunt then "Bones crack under your " ++ kind ++ "." else "Your " ++ kind ++ " bites deep."))
  | otherwise = (1, Nothing)
  where
    body = crBody (creature (mbLook m))
    (k, material) = weaponMake w
    kind = map toLower (show k)
    blunt = damageType w == Bludgeoning
    weak = weakness (damageType w) (mbLook m)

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
