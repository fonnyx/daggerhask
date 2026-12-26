-- | Getting about, and what comes of it: falls, traps, doors, loot and the map.
module Daggerhask.Game.Explore
  ( movePlayer, draught, springTraps, rearm, spikesOut, trapKnown, moveDoors, pickUp, explore
  ) where

import Prelude hiding (cos, sin)
import Data.List (partition)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Game.Charms
import Daggerhask.Game.Combat
import Daggerhask.Game.Creatures
import Daggerhask.Game.Jobs
import Daggerhask.Game.Magic
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Noise (ffloor)
import Daggerhask.Trig (cos, sin)
import Daggerhask.World

movePlayer :: World -> Float -> Input -> Game -> Game
movePlayer world dt inp g = landed ((if running then practise plAthletics (\v q -> q { plAthletics = v }) (dt * 0.05) else id) g { gPlayer = p' })
  where
    p = gPlayer g
    yaw = wrap (plYaw p + inTurn inp)
    f = inForward inp; s = inStrafe inp
    len = sqrt (f * f + s * s)
    moving = len > 0.01
    running = moving && inRun inp && plFatigue p > 1
    speed = (if running then 5.5 + plAthletics p * 0.03 else 3.2) / max 1 len * wading world g (playerAt p)
    dx = (sin yaw * f + cos yaw * s) * speed * dt
    dz = (cos yaw * f - sin yaw * s) * speed * dt
    (x, z) = slide world g 0.35 freely (plY p) (plX p, plZ p) (dx, dz)
    ground = footing world g (plY p) x z
    gap = plY p - ground
    jumping = inJump inp && gap < 0.1 && plFatigue p > 5
    vel = if jumping then 4.4 else plVelY p
    airborne = vel > 0 || gap > 0.7
    (y, vel')
      | airborne = let v = vel - 12 * dt; q = plY p + v * dt in if q <= ground then (ground, 0) else (q, v)
      | otherwise = (plY p + (ground - plY p) * min 1 (dt * 14), 0)
    -- How far they fell, going by their speed, and how much of that they can
    -- take. A blow to the feet, so armour is no help.
    landed | plVelY p < 0 && vel' == 0, hurt > 0, not (wears Feather p) = say "You land hard." . harm hurt
           | otherwise = id
    hurt = 6 * (plVelY p * plVelY p / 24 + max 0 gap - 2.5 - 0.02 * plAthletics p)
    fatigue = plFatigue p + dt * (if running then -2.5 else if moving then 1 else 4) - (if jumping then 4 else 0)
    p' = p { plX = x, plZ = z, plY = y, plVelY = vel', plYaw = yaw
           , plPitch = max (-1.2) (min 1.2 (plPitch p + inLook inp))
           , plBob = if moving && not airborne then plBob p + dt * (if running then 11 else 7.5) else plBob p
           , plFatigue = max 0 (min (plMaxFatigue p) fatigue) }

-- | A hint for someone who has just come near a secret door, on the side that
-- it is hidden from.
draught :: World -> Game -> Game -> Game
draught world before after
  | gArea after == Crypt, or [ near after i d && not (near before i d) | (i, d) <- zip [0 ..] (V.toList (lvDoors (wCrypt world))) ] = say "You feel a draught from the wall." after
  | otherwise = after
  where
    near g i d = case dMake d of
      Secret into _ | not (known g i d), let o = -0.5 * fromIntegral into, let at = if dSpansX d then (dX d, dY d, dZ d + o) else (dX d + o, dY d, dZ d) ->
        distTo (gPlayer g) at < 3.5 && sightline world g (headAt (playerAt (gPlayer g))) (headAt at)
      _ -> False

-- | Set off the traps that players tread on, and see to those that were set
-- off before. A step onto a plate gives a moment to get clear of it. A trap is
-- ready again some time after, once nobody is standing on it. Monsters know
-- where to put their feet, but neither spikes nor fire make an exception for them.
springTraps :: World -> Float -> Game -> Game -> Game
springTraps world dt before after = case livingIn Crypt after of
  [] -> after
  inside -> asEach (take 1 inside) (\h -> V.ifoldl' (go inside) h (lvTraps (wCrypt world))) after
  where
    go inside g i t = case M.lookup i (gTraps g) of
      Just s | s < rearm ->
        let s' = s + dt; due at = s < at && s' >= at
        in (case tpMake t of
              Spikes | due 0.4 -> foldr (stabMob t) (asEach (filter (over g) inside) stab g) [0 .. length (mobsHere g) - 1]
                     | s >= 0.4 && s < 1.5 -> asEach [ k | k <- inside, over g k, not (over before k) ] stab g
              Spitter x y z _ | due 0.3 -> spit t (x, y, z) g
              _ -> g)
           `then'` M.insert i (if s' >= rearm && not (null treading) then rearm - 0.01 else min rearm s')
      _ | not (null treading) -> asEach treading (say "Something clicks underfoot.") g `then'` M.insert i 0
        | otherwise -> g
      where
        -- A ring of Feather makes its wearer too light for the plates.
        treading = [ k | k <- inside, let q = playerOf k g, not (wears Feather q), on 0.65 0.12 t (playerAt q) ]
        over h k = on 0.85 0.5 t (playerAt (playerOf k h))
    then' g f = g { gTraps = f (gTraps g) }
    on r h t (x, y, z) = abs (x - tpX t) < r && abs (z - tpZ t) < r && y > tpY t - 0.5 && y < tpY t + h
    stab g = let (n, g') = roll g in say "Spikes shoot up from the floor!" (hurtPlayer ((8 + 8 * n) * menace g) g')
    stabMob t i g = case drop i (mobsHere g) of
      m : _ | hostile (mbLook m), mbState m /= Dead, on 0.85 0.5 t (mobAt m) -> damageMob i (12 * menace g) g
      _ -> g
    -- At chest height over the plate, wherever anyone has got to.
    spit t (x, y, z) g = let (dx, dy, dz) = (tpX t - x, tpY t + 1.2 - y, tpZ t - z); k = 9 / sqrt (dx * dx + dy * dy + dz * dz)
                         in g { gShots = Shot x y z (dx * k) (dy * k) (dz * k) shotLife True Firebolt nobody Crypt False : gShots g }

-- | Seconds after which a trap is ready again.
rearm :: Float
rearm = 4

-- | How far out some spikes are, from 0 to 1, so many seconds after the click.
spikesOut :: Float -> Float
spikesOut s | s < 0.4 = max 0 ((s - 0.35) * 20)
            | otherwise = max 0 (min 1 ((2.2 - s) / 0.7))

-- | Does the player know of this trap, from setting it off or with True Sight?
trapKnown :: Game -> Int -> Bool
trapKnown g i = M.member i (gTraps g) || plSight (gPlayer g)

moveDoors :: World -> Float -> Game -> Game
moveDoors world dt g = g { gDoors = M.mapWithKey go (gDoors g) }
  where go i (DoorState o opening) = DoorState (max 0 (min 1 (o + (if opening then 1 else -1) * speed i * dt))) opening
        -- Water takes its time.
        speed i = case dMake <$> lvDoors (wCrypt world) V.!? i of Just (Flood _) -> 0.25; _ -> 2

pickUp :: Game -> Game
pickUp g = foldl collect g { gItems = M.insert (gArea g) rest (gItems g) } taken
  where
    p = gPlayer g
    (taken, rest) = partition (\i -> distTo p (itX i, itY i, itZ i) < 1) (M.findWithDefault [] (gArea g) (gItems g))
    collect h i = case itLoot i of
      -- As much for everyone as for someone alone, so that nobody has to be first.
      LootGold n -> asEach (party h) (say ("You find " ++ show n ++ " gold.") . onPlayer (\q -> q { plGold = plGold q + n })) h
      LootPotion -> asEach (party h) (say "You find a healing potion." . onPlayer (\q -> q { plPotions = plPotions q + 1 })) h
      LootRelic | Just j <- gJob h -> if jbState j == Underway then fulfil ("You have " ++ jbTarget j ++ "!") h
                                        else say ("You have " ++ jbTarget j ++ ", but gave up the job.") h
      LootRelic -> sayAll "You have the Ashen Chalice! Return to the elder." h { gQuest = Recovered }

-- | Mark crypt cells near the player as seen, for the automap.
explore :: World -> Game -> Game
explore world g
  | gArea g /= Crypt || S.member (cx, cz, k) (gSeen g) && S.member (cx + 1, cz + 2, k) (gSeen g) = g
  | otherwise = g { gSeen = foldr S.insert (gSeen g) [ (cx + i, cz + j, k) | i <- [-2 .. 2], j <- [-2 .. 2] ] }
  where
    p = gPlayer g
    cx = ffloor (plX p / 2.5); cz = ffloor (plZ p / 2.5)
    k = lvStorey (wCrypt world) (playerAt p)
