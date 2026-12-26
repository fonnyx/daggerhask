-- | Swinging, blocking and being hurt.
module Daggerhask.Game.Combat
  ( Drag (..), noDrag, strokes, steering, inDanger, swingTime, followPace, followWindow, committed, fight, damageMob
  , guardRest, guardWindow, guardLets, Block (..), guardAgainst, jolt, turnedAside, takeOnGuard, hurtPlayer, harm
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M

import Daggerhask.Dungeon (CryptSpec (..), Goal (..))
import Daggerhask.Game.Charms
import Daggerhask.Game.Creatures
import Daggerhask.Game.Gear
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..), SwingDir (..), Weapon (..), WeaponKind (..), weaponMake)
import Daggerhask.World

-- | What the button for swinging has done since it was pressed.
data Drag = Drag
  { drHeld :: Maybe Float      -- ^ seconds, if it is down
  , drX, drY :: !Float         -- ^ mouse movement towards the next stroke
  , drStruck :: !Bool          -- ^ whether this press has made a stroke yet
  } deriving (Eq, Show)

noDrag :: Drag
noDrag = Drag Nothing 0 0 False

-- | Turn the swing button into strokes. Dragging the mouse while it is down
-- strikes in that direction, as often as the weapon allows; letting go
-- without having dragged strikes in the direction given. The result also says
-- whether the stroke was dragged. While the player is committed to a swing,
-- movement counts for nothing.
strokes :: Float -> SwingDir -> Bool -> (Bool, Bool, Bool) -> (Float, Float) -> Drag -> (Drag, Maybe (SwingDir, Bool))
strokes dt anyDir busy (pressed, released, down) (mx, my) d0
  | drHeld d == Nothing = (noDrag, Nothing)
  | released || not down = (noDrag, if released && not (drStruck d) then Just (maybe (anyDir, False) id dragged) else dragged)
  | dragged /= Nothing = (d { drX = 0, drY = 0, drStruck = True }, dragged)
  | otherwise = (d, Nothing)
  where
    d | busy = held { drX = 0, drY = 0 }
      | otherwise = held { drX = drX held + mx, drY = drY held + my }
    held | pressed && drHeld d0 == Nothing = noDrag { drHeld = Just 0 }
         | otherwise = d0 { drHeld = (+ dt) <$> drHeld d0 }
    dragged
      | max (abs (drX d)) (abs (drY d)) < 45 = Nothing
      | abs (drX d) > abs (drY d) = Just (if drX d < 0 then SwingLeft else SwingRight, True)
      | otherwise = Just (if drY d > 0 then SwingDown else SwingUp, True)

-- | Does the mouse still turn the view? It does through a quick click, so
-- that clicking while turning is smooth, but not through a drag.
steering :: Drag -> Bool
steering d = maybe True (< 0.15) (drHeld d) && not (drStruck d)

-- | Is anything after the player? Monsters that have not noticed them do not
-- count, nor do distant pursuers that have lost sight of them.
inDanger :: World -> Game -> Bool
inDanger world g = any (not . shMine) (shotsHere g) || any threat (mobsHere g)
  where
    p = gPlayer g
    -- Something on another storey is no danger until it comes into sight.
    threat m = hostile (mbLook m) && mbState m `notElem` [Calm, Dead] && (d < 12 && not (storeysApart (mbY m) (plY p)) || d < 26 && seen)
      where
        d = distTo p (mobAt m)
        seen = sightline world g (headAt (mobAt m)) (headAt (playerAt p))

-- | Seconds a weapon takes to swing.
swingTime :: Weapon -> Float
swingTime w = case fst (weaponMake w) of Sword -> 0.42; Mace -> 0.54; Dagger -> 0.3

-- | How far into a swing it lands.
impactTime :: Weapon -> Float
impactTime w = swingTime w * 0.476

-- | The share of its usual time that a swing takes when it follows on from one
-- in another direction. Much nearer 1, and it would be better to repeat the
-- hardest blow than to vary them.
followPace :: Float
followPace = 0.8

-- | Seconds after a swing ends in which another can follow on from it.
followWindow :: Float
followWindow = 0.5

-- | Metres within which a swing lands. A thrust upwards goes further.
reachOf :: SwingDir -> Float
reachOf d = if d == SwingUp then 3.2 else 2.7

-- | The share of a sideways swing's damage felt by all but the nearest of
-- those it sweeps through.
sweepShare :: Float
sweepShare = 0.6

-- | Is the player too early in a swing to line up the next? They can once it
-- has landed, unless they are holding the button to block as well.
committed :: Bool -> Game -> Bool
committed blocking g = case gSwing g of
  Just (_, t) -> blocking || t < impactTime (plWeapon (gPlayer g))
  Nothing -> False

fight :: World -> Float -> Input -> Game -> Game
fight world dt inp g0 = let g = swinging world dt inp g0 in g { gGuard = guarding dt inp g }

swinging :: World -> Float -> Input -> Game -> Game
swinging world dt inp g = case gSwing g of
  Nothing | Just d <- inSwing inp -> begin (inAimed inp) d rested
          | otherwise -> rested
  Just (d, t)
    | t < impactTime (plWeapon p) && t' >= impactTime (plWeapon p) -> strike d next
    | otherwise -> next
    where
      t' = t + dt / (if flQuick (gFlow g) then followPace else 1)
      next | t' < swingTime (plWeapon p) = g { gSwing = Just (d, t'), gFlow = flow }
           | Just n <- flNext flow = begin True n g { gSwing = Nothing, gFlow = flow }
           | otherwise = g { gSwing = Nothing, gFlow = flow }
      -- Going on the same way is taken for the end of the last drag, and
      -- blocking calls off whatever was lined up.
      flow | inGuard inp = (gFlow g) { flNext = Nothing }
           | Just n <- inSwing inp, inAimed inp, n /= d, not (committed False g) = (gFlow g) { flNext = Just n }
           | otherwise = gFlow g
  where
    p = gPlayer g
    rested = g { gFlow = (gFlow g) { flLeft = max 0 (flLeft (gFlow g) - dt) } }
    begin aimed d h
      | plFatigue (gPlayer h) < 2 = h { gFlow = noFlow }
      | otherwise = onPlayer (\q -> q { plFatigue = plFatigue q - 2 })
          h { gSwing = Just (d, 0), gFlow = Flow (if aimed then Just d else Nothing) followWindow (aimed && follows) Nothing }
      where follows = flLeft (gFlow h) > 0 && maybe False (/= d) (flDir (gFlow h))
    -- A sideways swing goes on through everything in reach, and any other
    -- stops at the nearest.
    strike d h = case sortOn (\(_, m) -> distTo p (mobAt m)) (filter (inReach d) (zip [0 :: Int ..] (mobsHere h))) of
      [] -> h
      nearest : others ->
        let (landed, h') = foldl (hit d) ([], h) ((nearest, True) : [ (o, False) | d `elem` [SwingLeft, SwingRight], o <- others ])
            learn = practiseWeapon (plWeapon p)
            -- An enchantment is only spent on what it did.
            worn = drain (case magic of
              Just Flame -> length landed
              Just Reaping -> fromEnum (False `elem` landed)
              Just Riposte -> fromEnum (riposting && True `elem` landed)
              Nothing -> 0)
            spent = if riposting && True `elem` landed then \q -> q { gPoise = 0 } else id
        in if null landed then say "You miss." (learn 0.04 h') else learn 0.18 (worn (spent h'))
    magic = atWork p
    riposting = magic == Just Riposte && gPoise g > 0
    -- Also gives who was hit so far: whether each was the nearest.
    hit d (landed, h) ((i, m), first)
      | r1 < chance = (first : landed, damageMob i (dmg + fire) (drinkFire (maybe id say (if first then feel' else Nothing) h2)))
      | otherwise = (landed, rouse i h2)
      where
        (r1, h1) = roll h; (r2, h2) = roll h1
        (accuracy, power) = case d of SwingDown -> (-10, 1.35); SwingUp -> (12, 0.8); _ -> (0, if first || magic == Just Reaping then 1 else sweepShare)
        chance = (skill + 35 + accuracy - crArmour (creature (mbLook m))) / 100
        (bite, feel) = weaponBite (plWeapon p) m
        (least, spread) = baseDamage
        dmg = (least + spread * r2) * power * (if riposting && first then riposteForce else 1) * weaponPower (plWeapon p) * (1 + skill / 150) * bite
        skill = weaponSkill (plWeapon p) p
        burning = magic == Just Flame
        -- Iron drinks this fire like any other, and it is the worse for it.
        drinks = burning && warded m
        fire = if burning && not drinks then flameHeat * swingTime (plWeapon p) / swingTime IronSword * (if first then 1 else sweepShare) else 0
        feel' | drinks && not (mbCharged m) = Just "The ironbound drinks the fire from your weapon."
              | burning && bite < 0.5 && crBody (creature (mbLook m)) == OfMist = Just "Your weapon finds nothing, but its fire catches."
              | riposting = Just "You strike back hard."
              | otherwise = feel
        drinkFire q | drinks = setMobs [ if j == i then o { mbCharged = True } else o | (j, o) <- zip [0 ..] (mobsHere q) ] q
                    | otherwise = q
    inReach d (_, m) = mbState m /= Dead && hostile (mbLook m) && distTo p (mobAt m) < reachOf d
      && angleOff p (mbX m) (mbZ m) < 0.65 && sightline world g (headAt (playerAt p)) (headAt (mobAt m))
    rouse i h = setMobs [ if j == i && mbState m == Calm then m { mbState = Hunting } else m | (j, m) <- zip [0 ..] (mobsHere h) ] h

damageMob :: Int -> Float -> Game -> Game
damageMob i raw g = foldr say (spill (setMobs (map snd results) g)) [ "You have slain " ++ victim j (mbLook m) ++ "." | (j, (True, m)) <- zip [0 :: Int ..] results ]
  where
    dmg = raw / grit g
    results = [ if j == i && mbState m /= Dead then hit m else (False, m) | (j, m) <- zip [0 ..] (mobsHere g) ]
    hit m | mbHealth m <= dmg = (True, m { mbHealth = 0, mbAnim = 0, mbState = Dead })
          | otherwise = (False, m { mbHealth = mbHealth m - dmg, mbState = case mbState m of Winding t -> Winding (t + 0.15); Calm -> Hunting; s -> s })
    -- A mimic's gold is real enough.
    spill h = h { gItems = M.insertWith (flip (++)) (gArea h) [ Item (LootGold (20 + 5 * csTier (cryptSpec g))) (mbX m) (mbY m) (mbZ m) | (True, m) <- results, mbLook m == LMimic ] (gItems h) }
    victim j l = case gJob g of
      Just job | gArea g == Crypt, j == 0, Slay _ <- jbGoal job -> jbTarget job
               | l == LLich -> "a dead sorcerer"
      _ | l == LLich -> nameOf l
        | otherwise -> withArticle (nameOf l)

-- | Raise or lower the guard. A swing lowers it, and it comes back up
-- afterwards if the button is still held. Rest only counts with the button
-- up, so neither tapping it quickly nor swinging out of a guard can time a
-- block by luck.
guarding :: Float -> Input -> Game -> Guard
guarding dt inp g
  | gSwing g == Nothing && inGuard inp = gd { gdUp = Just (maybe 0 (+ dt) (gdUp gd)) }
  | gdUp gd /= Nothing = gd { gdUp = Nothing, gdRest = guardRest }
  | inGuard inp = gd
  | otherwise = gd { gdRest = max 0 (gdRest gd - dt) }
  where gd = (gGuard g) { gdJolt = max 0 (gdJolt (gGuard g) - dt * 5) }

-- | Seconds a lowered guard needs before it can be perfectly timed again.
guardRest :: Float
guardRest = 0.4

-- | How soon after raising a guard a blow must land to be perfectly timed.
guardWindow :: Weapon -> Float
guardWindow w = case fst (weaponMake w) of Dagger -> 0.2; _ -> 0.15

-- | The share of a blow that a held weapon lets through.
guardLets :: Weapon -> Float
guardLets w = case fst (weaponMake w) of Sword -> 0.5; Mace -> 0.4; Dagger -> 0.65

data Block = Unguarded | HeldBlock | TimedBlock deriving Eq

-- | How well the player is guarded against something coming from a point.
guardAgainst :: Float -> Float -> Game -> Block
guardAgainst x z g = case gdUp gd of
  Just t | angleOff p x z < 1 -> if t <= guardWindow (plWeapon p) && gdRest gd <= 0 then TimedBlock else HeldBlock
  _ -> Unguarded
  where gd = gGuard g; p = gPlayer g

jolt :: Float -> Game -> Game
jolt k g = g { gGuard = (gGuard g) { gdJolt = k } }

-- | After a perfectly timed block, a riposte can follow.
turnedAside :: Game -> Game
turnedAside g = (jolt 2 g) { gPoise = poiseTime }

-- | Take a blow on a held weapon that lets some share through. That is
-- tiring, and an exhausted player's guard gives way.
takeOnGuard :: Float -> Float -> Game -> Game
takeOnGuard lets raw g
  | plFatigue (gPlayer g) < cost = say "You are too tired to hold your guard." (hurtPlayer raw g { gGuard = (gGuard g) { gdUp = Nothing, gdRest = guardRest } })
  | otherwise = jolt 1 (hurtPlayer (raw * lets) (onPlayer (\p -> p { plFatigue = plFatigue p - cost }) g))
  where cost = raw * (if wears Bulwark (gPlayer g) then 0.4 else 0.8)

hurtPlayer :: Float -> Game -> Game
hurtPlayer raw g = harm (raw * armourLets (plArmour (gPlayer g))) g

-- | Whatever they are wearing.
harm :: Float -> Game -> Game
harm dmg g = onPlayer (\p -> p { plHealth = max 0 (plHealth p - dmg) }) g { gHelping = Nothing, gHurt = min 1 (gHurt g + 0.35 + dmg / 30) }
