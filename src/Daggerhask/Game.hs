-- | Game state and rules. Everything here is pure: 'step' advances the game
-- by a time slice given the player's input.
module Daggerhask.Game
  ( World (..), buildWorld, worldFor, level
  , Job (..), JobState (..), jobOnOffer, objective, cryptName, whereabouts
  , Dest (..), destinations, journey, afterDark
  , Game (..), Player (..), Mob (..), MobState (..), Shot (..), Item (..), Screen (..), Quest (..), Armour (..), Enchantment (..), Charm (..), Ring (..), Spell (..), Mark (..), placeName, spellName, spellCost, blinkCost, blinkFlash, magickaCap, potionStrength, healingPace, revealed, warded, weaponName, armourName, weaponStats, DamageType (..), damageType, weakness, swingTime, carried, enchantName, enchantPrice, enchantCharge, charmOn, atWork, rechargePrice, ringName, ringLine, ringPrice, wears, fingers, enchantsSold, ringsSold, capital, DoorState (..)
  , Guard (..), guardRest, guardWindow, Flow (..), noFlow, followPace, followWindow, committed
  , Input (..), noInput, Drag (..), noDrag, strokes, steering, newGame, cryptLayout, themeAt, airOf, mobsIn, step, castTime, castCooldown, shotLife
  , doorOpenness, known, charted, waterOver, trapKnown, spikesOut, rearm, eyeHeight, charLevel, isNight, inDanger, casting, chanting, playerAt, mobAt, headAt, between, sightline, blockedAt, hostile, fracOf, Creature (..), Body (..), creature, riteTime, reelTime, wolfRetreat, wolvesBold, choices, focusName, questLine
  ) where

import Daggerhask.Game.Charms
import Daggerhask.Game.Combat
import Daggerhask.Game.Creatures
import Daggerhask.Game.Explore
import Daggerhask.Game.Gear
import Daggerhask.Game.Jobs
import Daggerhask.Game.Magic
import Daggerhask.Game.Monsters
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Game.Travel
import Daggerhask.Game.Use
import Daggerhask.World

step :: World -> Float -> Input -> Game -> Game
step world dt inp g = case gScreen g of
  Title | inUse inp -> say "Seek out Elder Maerwyn at the crossroads." g { gScreen = Playing }
        | otherwise -> g
  Slain -> g
  Victory | inUse inp || inBack inp -> g { gScreen = Playing }
          | otherwise -> g
  Leaving | inBack inp -> g { gScreen = Playing }
          | otherwise -> g
  Sheet | inSheet inp || inBack inp -> g { gScreen = Playing }
        | otherwise -> g
  Inventory | inInventory inp || inBack inp -> g { gScreen = Playing }
            | inSpell inp -> g { gScreen = Rings }
            | Just n <- inChoice inp -> ready n g
            | otherwise -> g
  Rings | inInventory inp || inBack inp -> g { gScreen = Playing }
        | inSpell inp -> g { gScreen = Inventory }
        -- Or everyone would swap them for each blow.
        | Just n <- inChoice inp -> if inDanger world g then say "You cannot change rings with enemies about." g else tryRing n g
        | otherwise -> g
  Automap up | inMap inp || inBack inp -> g { gScreen = Playing }
             | inTravel inp -> unfold g
             | Just (_, dir) <- inPick inp, dir /= 0, let lv = level world (gArea g); storey = lvStorey lv (playerAt (gPlayer g)) -> g { gScreen = Automap (max (-storey) (min (lvStoreys lv - 1 - storey) (up + round (signum dir)))) }
             | otherwise -> g
  Travel i | inTravel inp || inBack inp -> g { gScreen = Playing }
           | Just dir <- inPick inp -> g { gScreen = Travel (towards dir i g) }
           | inUse inp -> setOut world (destinations g !! max 0 (min (length (destinations g) - 1) i)) g { gScreen = Playing }
           | otherwise -> g
  Talk _ _ svc
    | Just n <- inChoice inp, Just s <- svc, (_, act) : _ <- drop (n - 1) (choices s g), n > 0 -> act world g { gScreen = Playing }
    | inUse inp || inBack inp -> g { gScreen = Playing }
    | otherwise -> g
  Playing
    | inBack inp -> g { gScreen = Leaving }
    | inSheet inp -> g { gScreen = Sheet }
    | inInventory inp -> g { gScreen = Inventory }
    | inMap inp -> g { gScreen = Automap 0 }
    | inTravel inp -> unfold g
    | Just n <- inChoice inp, gSwing g == Nothing -> live (ready n g)
    | otherwise -> live g
  where
    live = checkDeath . checkQuarry . pickUp . explore world . gather . moveShots world dt . prowl world (gClock g) . moveMobs world dt . fight world dt inp
         . magic world inp . blink world inp . useThing world inp . moveDoors world dt . (\h -> springTraps world dt h (draught world h (movePlayer world dt inp h))) . tick world dt

tick :: World -> Float -> Game -> Game
tick world dt g = onPlayer rest g
  { gClock = gClock g + realToFrac dt * 0.2
  , gHurt = max 0 (gHurt g - dt * 2)
  , gBlink = max 0 (gBlink g - dt)
  , gPoise = max 0 (gPoise g - dt)
  , gCast = case gCast g of Just t | t + dt < castCooldown -> Just (t + dt); _ -> Nothing
  , gLog = [ (t - dt, s) | (t, s) <- gLog g, t > dt ] }
  where
    rest p = p { plMagicka = min (magickaCap p) (plMagicka p + dt * magickaRate p)
               , plHealth = min (plMaxHealth p) (plHealth p + dose p), plHealing = plHealing p - dose p }
    dose p = min (plHealing p) (dt * healingPace)
    -- A trickle in a fight; from empty to full in ten seconds otherwise.
    magickaRate p = if inDanger world g then 0.5 else plMaxMagicka p / 10

checkDeath :: Game -> Game
checkDeath g
  | plHealth p > 0 = g
  | wears LastBreath p = say "Your ring throws your death back, and goes dark." (setMobs (map reel (mobsHere g)) (onPlayer (\q -> q { plHealth = lastBreath * plMaxHealth q, plDim = True }) g))
  | otherwise = g { gScreen = Slain }
  where
    p = gPlayer g
    reel m | hostile (mbLook m), mbState m /= Dead, distTo p (mobAt m) < breathReach = m { mbState = Reeling breathReel }
           | otherwise = m
