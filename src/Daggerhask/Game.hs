-- | Game state and rules. Everything here is pure: 'step' advances the game
-- by a time slice given the player's input, and 'stepAll' given that of each
-- player in a party.
module Daggerhask.Game
  ( World (..), buildWorld, worldFor, level
  , Job (..), JobState (..), jobOnOffer, objective, cryptName, whereabouts
  , Dest (..), destinations, journey, afterDark
  , Game (..), Member (..), members, party, seenBy, living, downed, join, setAside, bringBack, keepable, helpTime, grit, newPlayer, Wish (..), stepAll, homeOf, shotsHere, nobody, Player (..), Mob (..), MobState (..), Shot (..), Item (..), Screen (..), Quest (..), Armour (..), Enchantment (..), Charm (..), Ring (..), Spell (..), Mark (..), placeName, spellName, spellCost, blinkCost, blinkFlash, magickaCap, potionStrength, healingPace, revealed, warded, weaponName, armourName, weaponStats, DamageType (..), damageType, weakness, swingTime, carried, enchantName, enchantPrice, enchantCharge, charmOn, atWork, rechargePrice, ringName, ringLine, ringPrice, wears, fingers, enchantsSold, ringsSold, capital, DoorState (..)
  , Guard (..), guardRest, guardWindow, Flow (..), noFlow, followPace, followWindow, committed
  , Input (..), noInput, Drag (..), noDrag, strokes, steering, newGame, cryptLayout, themeAt, airOf, mobsIn, step, castTime, castCooldown, shotLife
  , doorOpenness, known, charted, waterOver, trapKnown, spikesOut, rearm, eyeHeight, charLevel, isNight, inDanger, casting, chanting, playerAt, mobAt, headAt, between, sightline, blockedAt, hostile, fracOf, Creature (..), Body (..), creature, riteTime, reelTime, wolfRetreat, wolvesBold, choices, focusName, questLine
  ) where

import qualified Data.Map.Strict as M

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
import Daggerhask.Game.Together
import Daggerhask.Game.Travel
import Daggerhask.Game.Use
import Daggerhask.World

-- | Advance a game that is all one player's. Any fellows stand still.
step :: World -> Float -> Input -> Game -> Game
step world dt inp g = stepAll world dt (M.singleton (gSelf g) inp) g

-- | Advance the game given what each player does. First those with a menu open
-- see to it, and then time passes for everyone, unless they all have one open.
-- So a player alone can stop to think, but nobody can stop the others.
stepAll :: World -> Float -> M.Map Int Input -> Game -> Game
stepAll world dt inputs g0
  | null acting = g1
  | otherwise = pass world' dt (M.fromList acting) g1
  where
    -- Someone may just have taken a job, while another is at the crypt's door.
    world' | cryptSpec g1 == cryptSpec g0 = world
           | otherwise = worldFor world g1
    (g1, acting) = foldl attended (g0, []) (party g0)
    attended (g, done) k =
      let inp = M.findWithDefault noInput k inputs
          (free, h) = attend world inp (seenBy k g)
      in (seenBy (gSelf g0) h, [ (k, inp) | free ] ++ done)

-- | See to whatever menu the player has open. Tells whether they have none, and
-- so are free to act.
attend :: World -> Input -> Game -> (Bool, Game)
attend world inp g = case gScreen g of
  Title | inUse inp -> busy (say "Seek out Elder Maerwyn at the crossroads." g { gScreen = Playing })
        | otherwise -> busy g
  Slain -> busy g
  Victory | inUse inp || inBack inp -> busy g { gScreen = Playing }
          | otherwise -> busy g
  Leaving | inBack inp -> busy g { gScreen = Playing }
          | otherwise -> busy g
  Sheet | inSheet inp || inBack inp -> busy g { gScreen = Playing }
        | otherwise -> busy g
  Inventory | inInventory inp || inBack inp -> busy g { gScreen = Playing }
            | inSpell inp -> busy g { gScreen = Rings }
            | Just n <- inChoice inp -> busy (ready n g)
            | otherwise -> busy g
  Rings | inInventory inp || inBack inp -> busy g { gScreen = Playing }
        | inSpell inp -> busy g { gScreen = Inventory }
        -- Or everyone would swap them for each blow.
        | Just n <- inChoice inp -> busy (if inDanger world g then say "You cannot change rings with enemies about." g else tryRing n g)
        | otherwise -> busy g
  Automap up | inMap inp || inBack inp -> busy g { gScreen = Playing }
             | inTravel inp -> busy (unfold g)
             | Just (_, dir) <- inPick inp, dir /= 0, let lv = level world (gArea g); storey = lvStorey lv (playerAt (gPlayer g)) -> busy g { gScreen = Automap (max (-storey) (min (lvStoreys lv - 1 - storey) (up + round (signum dir)))) }
             | otherwise -> busy g
  Travel i | inTravel inp || inBack inp -> busy g { gScreen = Playing }
           | Just dir <- inPick inp -> busy g { gScreen = Travel (towards dir i g) }
           | inUse inp -> busy (setOut world (destinations g !! max 0 (min (length (destinations g) - 1) i)) g { gScreen = Playing })
           | otherwise -> busy g
  Talk _ _ svc
    | Just n <- inChoice inp, Just s <- svc, (_, act) : _ <- drop (n - 1) (choices s g), n > 0 -> busy (act world g { gScreen = Playing })
    | inUse inp || inBack inp -> busy g { gScreen = Playing }
    | otherwise -> busy g
  Playing
    | inBack inp -> busy g { gScreen = Leaving }
    | inSheet inp -> busy g { gScreen = Sheet }
    | inInventory inp -> busy g { gScreen = Inventory }
    | inMap inp -> busy g { gScreen = Automap 0 }
    | inTravel inp -> busy (unfold g)
    | Just n <- inChoice inp, gSwing g == Nothing -> (True, ready n g)
    | otherwise -> (True, g)
  where busy h = (False, h)

-- | Let time pass. Each rule is either for every player who has not fallen, one
-- after another, or for the world they share.
pass :: World -> Float -> M.Map Int Input -> Game -> Game
pass world dt inputs g0
  = each checkDeath . checkQuarry . each pickUp . each (explore world) . each gather . moveShots world dt . prowl world (gClock g0) . moveMobs world dt
  . given (\inp -> fight world dt inp . magic world inp . blink world inp . helpUp world dt inp . useThing world inp) . moveDoors world dt
  . (\g -> springTraps world dt g (given (\inp h -> draught world h (movePlayer world dt inp h)) g)) . each (tick world dt)
  $ g0 { gClock = gClock g0 + realToFrac dt * 0.2 }
  where
    each f g = asEach (living g) f g
    -- Those with a menu open do nothing.
    given f = each (\g -> f (M.findWithDefault noInput (gSelf g) inputs) g)

-- | What time does to a player by itself.
tick :: World -> Float -> Game -> Game
tick world dt g = onPlayer rest g
  { gHurt = max 0 (gHurt g - dt * 2)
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
