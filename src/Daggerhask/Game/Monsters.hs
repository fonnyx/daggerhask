-- | What creatures do: hunt, strike, flee and wander, and where they turn up.
module Daggerhask.Game.Monsters
  ( wolvesBold, gather, prowl, lairsBehind, moveMobs
  ) where

import Prelude hiding (atan2, cos, sin)
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)

import Daggerhask.Game.Combat
import Daggerhask.Game.Creatures
import Daggerhask.Game.Magic
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Game.Turn
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Overworld (folkOf)
import Daggerhask.Province
import Daggerhask.Sprites (Look (..))
import Daggerhask.Trig (atan2, cos, sin)
import Daggerhask.World

-- | Wolves hunt outdoors at night, and keep away from the village.
wolvesBold :: Game -> Bool
wolvesBold g = isNight g && gArea g == Wilds && not (nearVillage (plX p) (plZ p)) where p = gPlayer g

-- | Coming up to another settlement, meet its people. Those of the last one
-- are forgotten, unless they are about because of someone else in the party.
-- Wolves on the player's trail are not.
gather :: Game -> Game
gather g
  | gArea g /= Wilds || tnId t == gTown g || d > townRadius (tnKind t) + 120 = g
  | otherwise = setMobs ((if tnId t `elem` met then [] else folk) ++ [ m | m <- mobsHere g, mbLook m == LWolf || maybe False (`elem` met) (homeOf m) ]) g { gTown = tnId t }
  where
    p = gPlayer g
    (t, d) = townNear (plX p) (plZ p)
    met = map meTown (M.elems (gFellows g))
    folk = [ Mob l x (groundAt x z) z (crHealth (creature l)) (hash 3 i 0) 0 False [] (folkId (tnId t) i) nobody Calm | (i, (l, x, z)) <- zip [0 ..] (folkOf t) ]

-- | Now and then a wolf pack picks up someone's trail, given the time before
-- this step. A pack that everyone has left far behind is forgotten.
prowl :: World -> Double -> Game -> Game
prowl world before g0 = case livingIn Wilds g0 of
  [] -> g0
  ks -> asEach [ks !! (preyBeat (gClock g0) `mod` length ks)] (trail world before [ playerOf k g0 | k <- ks ]) g0

-- | Which wait for a pack this is. The members of a party take turns to have
-- one after them, so that there are no more wolves for there being more people.
preyBeat :: Double -> Int
preyBeat t = floor (t / 5)  -- every 25 seconds of play

-- | A pack on the player's trail, given everyone who is outdoors.
trail :: World -> Double -> [Player] -> Game -> Game
trail world before outdoors g
  | not (null wolves) = if all far wolves then setMobs others g else g
  | not (wolvesBold g) || preyBeat before == preyBeat (gClock g) = g
  | r1 < 0.25 && length lairs >= 2 = setMobs (others ++ take (if r3 < 0.5 then 2 else 3) lairs) g3
  | otherwise = g1
  where
    (wolves, others) = partition ((== LWolf) . mbLook) (mobsHere g)
    far m = and [ distTo p (mobAt m) > 60 | p <- outdoors ]
    (r1, g1) = roll g; (r2, g2) = roll g1; (r3, g3) = roll g2
    lairs = lairsBehind world r2 g

-- | Places for a pack to come from: behind the player, a few metres apart.
lairsBehind :: World -> Float -> Game -> [Mob]
lairsBehind world r g = [ Mob LWolf x y z (crHealth (creature LWolf)) 0 0 False [] (wolfId (gRolls g) k) nobody Hunting | k <- [0 .. 7]
            , let a = plYaw p + pi + (r - 0.5) * 1.5 + (fromIntegral k - 3.5) * 0.14, let x = plX p + 24 * sin a, let z = plZ p + 24 * cos a, let y = groundOf (wWilds world) x z
            , not (nearVillage x z), not (blockedAt world g x y z), null (lvObstacles (wWilds world) x z) ]
  where p = gPlayer g

-- | Give every creature its turn, wherever there are players.
moveMobs :: World -> Float -> Game -> Game
moveMobs world dt g0 = foldl (\g a -> asEach (take 1 (livingIn a g)) (moveHere world dt) g) g0 [minBound .. maxBound]

-- | Give every creature in the player's area its turn, against whichever
-- player it has its mind on.
moveHere :: World -> Float -> Game -> Game
moveHere world dt g0 = foldl (\g (i, m) -> asEach [heeded world g m] (\h -> act h (i, m)) g) g0 (zip [0 ..] (mobsHere g0))
  where
    -- An earlier mob's turn never changes this one, so m is current. The
    -- exception is being raised from the dead, and then this turn is lost.
    act g (i, m)
      -- The dead only finish falling. One may have been raised this turn.
      | mbState m == Dead = if mbAnim m > 1 then g else setMobs [ if j == i then o { mbAnim = mbAnim o + dt } else o | (j, o) <- zip [0 ..] (mobsHere g) ] g
      | tuAway t > 60 = g
      | Frozen left <- mbState m = put t m { mbState = if left > dt then Frozen (left - dt) else Hunting, mbPath = [] } g
      | hostile (mbLook m) = fromMaybe (hunt t) (habit t)
      | otherwise = wander t
      where t = turnOf world dt g i m

-- | The player that a creature in this area has its mind on. It sees a blow
-- through once it has begun, notices whoever is in plain sight first, and
-- does not turn from one to another that is hardly any nearer.
heeded :: World -> Game -> Mob -> Int
heeded world g m = case livingIn (gArea g) g of
  [] -> gSelf g
  [k] -> k
  ks | busy && known' -> prey
     | mbState m == Calm, hostile (mbLook m), k : _ <- filter noticed near -> k
     | known' && mbState m /= Calm && away prey < 1.5 * away nearest -> prey
     | otherwise -> nearest
    where
      prey = mbPrey m
      known' = prey `elem` ks
      near = sortOn away ks
      nearest = foldr const prey near
  where
    away k = distTo (playerOf k g) (mobAt m)
    noticed k = away k < 12 && sightline world g (headAt (mobAt m)) (headAt (playerAt (playerOf k g)))
    busy = case mbState m of Winding _ -> True; Striking _ -> True; Reeling _ -> True; _ -> False

-- | What a creature does in its own way, if this is the time for it. For the
-- rest of its turn it does as the others do; see 'hunt'.
habit :: Turn -> Maybe Game
habit t = case mbLook (tuMob t) of
  LWolf -> wolfHabit t
  LMimic -> mimicHabit t
  LCaller -> callerHabit t
  LLich -> lichHabit t
  _ -> Nothing

-- | What every monster does: notice the player, give chase, strike, and
-- recover.
hunt :: Turn -> Game
hunt t = case mbState m of
  Calm | tuSees t && d < 12 -> become t Hunting
       | otherwise -> g
  Hunting
    | inReach t -> become t (Winding (crWindUp (tuKind t)))
    | d > crGivesUp (tuKind t) -> become t Calm
    | d < 1.3 -> put t m g
    | otherwise -> put t (chase t) g
  Winding left | left > dt -> put t (lunge t left) { mbState = Winding (left - dt) } g
               | otherwise -> strike t
  Striking left | left > dt -> become t (Striking (left - dt))
                | otherwise -> become t Hunting
  -- Stumbling back a step first, though not out of reach.
  Reeling left
    | left > dt -> put t (if left > reelTime - 0.25 then (walk t (toPlayer t + pi) 1 m) { mbYaw = mbYaw m } else m) { mbState = Reeling (left - dt) } g
    | otherwise -> become t Hunting
  _ -> g  -- the frozen and the dead were dealt with in 'moveMobs'
  where g = tuGame t; m = tuMob t; d = tuAway t; dt = tuDt t

-- | Some rush forward at the end of drawing back, faster than anyone walks but
-- not than they run. They go for where the player was when they set off.
lunge :: Turn -> Float -> Mob
lunge t left
  | crLunge (tuKind t) <= 0 || left > lungeTime || tuAway t < 1.1 = m
  | otherwise = walk t (if left > lungeTime - tuDt t then toPlayer t else mbYaw m) (crLunge (tuKind t) / lungeTime) m
  where m = tuMob t

-- | The moment a blow lands, or does not.
strike :: Turn -> Game
strike t
  | tuAway t >= 2.4 || not (tuLevel t) = after (Striking 0.4)
  -- Timing comes before luck, so that no dodge wastes a good block.
  | block == TimedBlock = say (if warded m then "You turn the blow aside, and its visor drops open." else "You turn the blow aside.") (turnedAside (after (Reeling reelTime)))
  | r1 < 0.78 - plAthletics p / 300 = touch (mbLook m) (meet (crDamage (tuKind t) * drunk * menace g * (0.5 + r2)) g2)
  | otherwise = say "You dodge the blow." g2
  where
    g = tuGame t; m = tuMob t; p = gPlayer g
    block = guardAgainst (mbX m) (mbZ m) g
    -- An ironbound puts what it drank into its next blow, landed or not.
    after s = put t m { mbCharged = False, mbState = s } g
    drunk = if mbCharged m then 1.5 else 1
    (r1, g1) = roll (after (Striking (crRecovery (tuKind t))))
    (r2, g2) = roll g1
    meet = if block == HeldBlock then takeOnGuard (guardLets (plWeapon p)) else hurtPlayer

-- | What a creature's blow does besides hurting.
touch :: Look -> Game -> Game
touch l = case l of
  LWraith -> say "The wraith's touch drains your magicka." . onPlayer (\q -> q { plMagicka = max 0 (plMagicka q - 12) })
  _ -> id

-- | A pack takes turns to lunge, with a pause after everyone has had one. The
-- rest circle leftwards, the way their sprites face.
wolfHabit :: Turn -> Maybe Game
wolfHabit t = case mbState m of
  _ | not (wolvesBold g) -> Just (put t (flee t m { mbState = Calm }) g)
  Hunting | d <= crGivesUp (tuKind t) && not myTurn -> Just (put t (veer t circling m) g)
  Striking left | left > tuDt t && left < wolfRetreat -> Just (put t (flee t m { mbState = Striking (left - tuDt t) }) g)
  _ -> Nothing
  where
    g = tuGame t; m = tuMob t; d = tuAway t
    pack = [ j | (j, o) <- zip [0 ..] (mobsHere g), mbLook o == LWolf, mbState o `notElem` [Calm, Dead] ]
    myTurn = take 1 (drop (floor (gClock g / 0.4) `mod` (length pack + 1)) pack) == [tuIndex t]
    circling = toPlayer t + pi / 2 + max (-1.5) (min 1.5 ((5 - d) * 0.6))

-- | A mimic waits until someone is close, and is then quicker than with its
-- later blows.
mimicHabit :: Turn -> Maybe Game
mimicHabit t
  | mbState m /= Calm = Nothing
  | tuAway t < 1.8 && tuLevel t && tuSees t = Just (become t (Winding 0.35))
  | otherwise = Just (put t m (tuGame t))
  where m = tuMob t

-- | A gravecaller keeps its distance, and raises the dead every so often.
callerHabit :: Turn -> Maybe Game
callerHabit t = case mbState m of
  Hunting
    | fracOf (mbAnim m / 6) < dt / 6 && not (null bodies) -> Just (become t (Winding riteTime))
    | tuSees t && d < 9 && not (inReach t) -> Just (put t (if chanting d m then m else flee t m) g)
  Winding left | left <= dt, (j, _) : _ <- bodies -> Just (raise j (become t (Striking 0.5)))
  _ -> Nothing
  where
    g = tuGame t; m = tuMob t; d = tuAway t; dt = tuDt t
    -- Fallen servants it can reach, nearest first. The first creature in a
    -- crypt is a job's quarry, and stays dead.
    bodies = sortOn (\(_, o) -> apart o)
      [ (j, o) | (j, o) <- zip [0 :: Int ..] (mobsHere g), j > 0, mbState o == Dead, mbLook o `elem` [LSkeleton, LGhoul]
      , apart o < 12, sightline (tuWorld t) g (headAt (mobAt m)) (headAt (mobAt o)) ]
    apart o = between (mobAt o) (mobAt m)
    raise j h = sayHere "The gravecaller raises the dead!"
      (setMobs [ if k == j then o { mbState = Hunting, mbHealth = 0.5 * crHealth (creature (mbLook o)) } else o | (k, o) <- zip [0 ..] (mobsHere h) ] h)

-- | A lich throws fire at anyone out of its reach.
lichHabit :: Turn -> Maybe Game
lichHabit t
  | tuSees t && maybe False (\since -> since >= 0 && since < tuDt t) (casting d m) = Just (put t m g { gShots = hex : gShots g })
  | otherwise = Nothing
  where
    g = tuGame t; m = tuMob t; d = tuAway t; p = gPlayer g
    y = mbY m + 1.5
    k = 8 / max 0.1 d
    hex = Shot (mbX m) y (mbZ m) ((plX p - mbX m) * k) ((plY p + 1.3 - y) * k) ((plZ p - mbZ m) * k) shotLife False Firebolt nobody (gArea g) False

-- | What those who mean no harm do. They stop for the player.
wander :: Turn -> Game
wander t
  | mbLook m == LElder || gArea g /= Wilds || tuAway t < 3 = put t m { mbAnim = 0 } g
  | hash 882 beat i < 0.33 = put t m g
  | otherwise = put t (walk t (if far then homeward else hash 881 beat i * 2 * pi) (crSpeed (tuKind t)) m) g
  where
    g = tuGame t; m = tuMob t; i = tuIndex t
    -- Pick a new heading every few seconds; stand still a third of the time.
    beat = ffloor (mbAnim m / 4) + i * 57
    town = townAt (fromMaybe (gTown g) (homeOf m))
    (hx, hz) = halfExtent (tnKind town)
    homeward = atan2 (tnX town - mbX m) (tnZ town - mbZ m)
    far = abs (mbX m - tnX town) > hx - 10 || abs (mbZ m - tnZ town) > hz + 2
