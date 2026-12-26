-- | Works out what should be heard by comparing the game before and after a
-- step, so that the rules themselves know nothing about sound.
module Daggerhask.Cues (cuesBetween, bedLevel, musicFor, musicLevel, embattled) where

import qualified Data.Map.Strict as M
import qualified Data.Vector as V

import Daggerhask.Dungeon (CryptSpec (..))
import Daggerhask.Game
import Daggerhask.Interior (Room (..), roomAt)
import Daggerhask.Music (Piece (..), hourAt)
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Province (landAt, tnId, townNear)
import Daggerhask.Sound
import Daggerhask.Sprites (Look (..))
import Daggerhask.Weather
import Daggerhask.World

-- | How loud each ambient loop should be now.
bedLevel :: Game -> Sound -> Float
bedLevel g s = case s of
  BedCrypt | gArea g == Crypt -> 0.8
  BedNight | outdoors && isNight g -> 0.7 * hushed
  BedDay | outdoors && not (isNight g) -> 0.6 * hushed
  BedRain | outdoors -> 0.8 * rain
  -- Indoors the outside is faint, and a tavern has its fire.
  BedNight | gArea g == Indoors && isNight g -> 0.12 * hushed
  BedDay | gArea g == Indoors && not (isNight g) -> 0.12 * hushed
  BedRain | gArea g == Indoors -> 0.25 * rain
  BedHearth | roomUse g == Just Tavern -> 0.5
  _ -> 0
  where
    outdoors = gArea g == Wilds
    weather = weatherAt (gClock g)
    rain = wtFall weather * (1 - snowAt (plX (gPlayer g)) (plZ (gPlayer g)))  -- snow makes no sound
    hushed = 1 - 0.8 * wtFall weather  -- birds and crickets mostly keep quiet meanwhile

-- | The music that suits where the player is, unless all is lost. Someone who has
-- fallen still hears it for as long as a friend can help them up.
-- Taverns have their own, and from the hour when they fill up it is for dancing.
-- Other buildings only let in what is played outside.
musicFor :: World -> Game -> Maybe Piece
musicFor world g
  | null (living g) = Nothing
  | gArea g == Crypt = Just (Below (csTheme (wSpec world)))
  | roomUse g == Just Tavern = Just (AtInn (tnId (fst (townNear x z))) (hour >= 17 || hour < 1))
  | otherwise = Just (Abroad (landAt x z) (hourAt (gClock g)))
  where
    x = plX (gPlayer g); z = plZ (gPlayer g)
    hour = snd (timeOfDay (gClock g)) / 60

-- | How loud that music should be now, and what goes over it in a fight.
musicLevel :: Game -> (Float, Float)
musicLevel g = case gArea g of
  Indoors | roomUse g /= Just Tavern -> (0.25, 0)
  _ -> (0.6, 0.75)

-- | Is there a fight for the music to take up? It must not give away a wraith
-- that is still stealing up on the player, as no other sound does.
embattled :: World -> Game -> Bool
embattled world g = not (null (living g)) && inDanger world g { gMobs = M.map (filter (not . stealing)) (gMobs g) }
  where stealing m = mbLook m == LWraith && mbState m == Hunting

-- | What the building the player is in is for, if they are in one.
roomUse :: Game -> Maybe Service
roomUse g | gArea g == Indoors = rmUse <$> roomAt (plX (gPlayer g)) (plZ (gPlayer g))
          | otherwise = Nothing

cuesBetween :: World -> Game -> Game -> [Cue]
cuesBetween world old new
  | recalled = [Cue CastRecall 0.6 0 1]
  | gArea old /= gArea new = [if Indoors `elem` [gArea old, gArea new] then Cue DoorCreak 0.7 0 1 else Cue Gate 0.8 0 1]
  | otherwise = concat [body, concat [ company k a b | (k, b) <- M.toList (gFellows new), Just a <- [M.lookup k (gFellows old)] ], menus, purse, doors, levers, traps, pack, concat [ mobCues i a b | (i, b) <- zip [0 ..] (mobs new), Just a <- [M.lookup (mbId b) before] ], spells]
  where
    -- Going back over a step can compare a game with itself; see "Daggerhask.Linked".
    cast = gCast new == Just 0 && gCast old /= Just 0
    recalled = cast && plSpell q == Recall && gMark new == gMark old
    p = gPlayer old; q = gPlayer new
    lv = level world (gArea new)
    mobs g = M.findWithDefault [] (gArea g) (gMobs g)
    before = M.fromList [ (mbId m, m) | m <- mobs old ]
    when' c x = [ x | c ]
    here s g = Cue s g 0 (vary 0)
    -- Slight pitch changes stop repeated sounds from being identical.
    vary i = 0.93 + 0.14 * hash 601 (floor (gClock new * 1000)) i

    -- Quieter with distance, much quieter through walls, panned by direction.
    at (x, y, z) s loud rate = [ Cue s g pan rate | g > 0.012 ]
      where
        dx = x - plX q; dz = z - plZ q
        ears = headAt (playerAt q)
        d = between ears (x, y, z)
        clear = d < 1 || sightline world new ears (x, y, z)
        g = loud * (if clear then 1 else 0.4) / (1 + (d / 5) * (d / 5))
        pan = 0.85 * min 1 (d / 1.5) * sin (atan2 dx dz - plYaw q)

    footstep = tread new
    tread g = case gArea g of
      Crypt | waterOver world g (playerAt (gPlayer g)) > 0.1 -> StepWater
      Wilds -> StepDirt
      Indoors | roomUse g /= Just Temple -> StepWood
      _ -> StepStone
    ran = plFatigue q < plFatigue p
    body = when' (ffloor (plBob p / pi) /= ffloor (plBob q / pi)) (here footstep (if ran then 0.42 else 0.28))
      ++ when' (plVelY p < -3 && plVelY q == 0) (if plVelY p < -8 && plHealth q < plHealth p then here Landing 0.9 else here footstep 0.6)
      -- One swing can start in the very step that another ends.
      ++ when' (maybe False (\(_, t) -> maybe True ((> t) . snd) (gSwing old)) (gSwing new)) (Cue Swing 0.5 0 (vary 0 * (if flQuick (gFlow new) then 1.15 else 1)))
      ++ when' (jolted > gdJolt (gGuard old)) (if jolted > 1 then here Parry 0.8 else here Clang 0.7)
      ++ when' (plHealth q < plHealth p && gScreen new /= Slain) (here Grunt 0.6)
      ++ when' (gScreen new == Slain && gScreen old /= Slain) (Cue Groan 0.9 0 1)
      ++ when' cast (case plSpell q of
        Firebolt -> here' CastFire 0.55; Frostbind -> here' CastFrost 0.55
        TrueSight -> Cue CastSight 0.5 (-0.25) (if plSight q then 1 else 0.75)
        Recall -> Cue CastRecall 0.45 (-0.25) 1.5)
      ++ when' (gBlink new > gBlink old) (here CastBlink 0.55)
      ++ when' (charLevel q > charLevel p) (Cue LevelUp 0.6 0 1)
    here' s g = Cue s g (-0.25) (vary 1)
    jolted = gdJolt (gGuard new)

    -- The same, from another player nearby. What they do is often only known a
    -- moment later, so none of this counts on seeing the very start of it.
    company k a b
      | meArea a /= meArea b = if gArea new `elem` [meArea a, meArea b] then uncurry (from (if meArea b == gArea new then v else u)) (if Indoors `elem` [meArea a, meArea b] then (DoorCreak, 0.7) else (Gate, 0.8)) 1 else []
      | meArea b /= gArea new = []
      | otherwise = concat
          [ if ffloor (plBob u / pi) /= ffloor (plBob v / pi) then hear (tread (seenBy k new)) (if plFatigue v < plFatigue u then 0.42 else 0.28) 1 else []
          , if plVelY u < -3 && plVelY v == 0 then (if plVelY u < -8 && plHealth v < plHealth u then hear Landing 0.9 1 else hear (tread (seenBy k new)) 0.6 1) else []
          , if maybe False (\(_, t) -> maybe True ((> t) . snd) (meSwing a)) (meSwing b) then hear Swing 0.5 (if flQuick (meFlow b) then 1.15 else 1) else []
          , if gdJolt (meGuard b) > gdJolt (meGuard a) then (if gdJolt (meGuard b) > 1 then hear Parry 0.8 1 else hear Clang 0.7 1) else []
          , if meScreen b == Slain then (if meScreen a /= Slain then hear Groan 0.9 1 else []) else if plHealth v < plHealth u then hear Grunt 0.6 1 else []
          , if maybe False (\t -> maybe True (> t) (meCast a)) (meCast b) then (case plSpell v of
              Firebolt -> hear CastFire 0.55 1; Frostbind -> hear CastFrost 0.55 1
              TrueSight -> hear CastSight 0.5 (if plSight v then 1 else 0.75); Recall -> hear CastRecall 0.45 1.5) else []
          , if meBlink b > meBlink a then hear CastBlink 0.55 1 else []
          , if plPotions v < plPotions u then hear Drink 0.6 1 else []
          , if plDim v && not (plDim u) then hear CastRecall 0.8 0.6 else []
          , if flared u v then hear FireBurst 0.35 1 else [] ]
      where
        u = mePlayer a; v = mePlayer b
        hear = from v
        from who s loud rate = at (headAt (playerAt who)) s loud (rate * vary (10 + k))

    menus = when' (gScreen old == Playing && isMenu (gScreen new)) (here Page 0.5)
      ++ when' (gScreen new == Victory && gScreen old /= Victory) (Cue Fanfare 0.7 0 1)
      ++ when' ((gQuest new == Recovered && gQuest old == Seeking) || jobIs Fulfilled) (Cue LevelUp 0.6 0 0.8)
    jobIs st = fmap jbState (gJob new) == Just st && fmap jbState (gJob old) /= Just st
    isMenu s = case s of Talk {} -> True; Sheet -> True; Inventory -> True; Rings -> True; Automap _ -> True; Travel _ -> True; Leaving -> True; _ -> False
    purse = when' (plGold p /= plGold q) (here Coins 0.45)
      ++ when' (plPotions q > plPotions p) (here Glass 0.45)
      ++ when' (plPotions q < plPotions p) (here Drink 0.6)
      ++ when' (plWeapon p /= plWeapon q || plArmour p /= plArmour q || plWorn p /= plWorn q) (here Equip 0.6)
      ++ when' (plDim q && not (plDim p)) (Cue CastRecall 0.8 0 0.6)
      ++ when' (flared p q) (here FireBurst 0.35)
    -- Did a weapon with Flame on it hit something?
    flared a b = or [ chKind c == Flame && chKind o == Flame && chLeft c < chLeft o | (c, o) <- M.elems (M.intersectionWith (,) (plCharms b) (plCharms a)) ]

    doors = concat
      [ at (headAt (dX d, dY d, dZ d)) s loud (vary i)
      | (i, DoorState o' opening') <- M.toList (gDoors new), Just d <- [lvDoors lv V.!? i]
      , let was = M.findWithDefault (DoorState 0 False) i (gDoors old), let DoorState o opening = was
      , (s, loud) <- [ case dMake d of Hinged -> (DoorCreak, 0.7); Portcullis -> (BarsRise, 2); Flood _ -> (WaterDrains, 2); Secret _ _ -> (StoneGrind, 0.8) | opening' /= opening ] ++ [ (DoorThud, 0.8) | o > 0 && o' == 0 ] ]

    levers = concat [ at (leX l, leY l + 1.2, leZ l) LeverClunk 0.7 1 | l <- lvLevers lv, M.member (leDoor l) (gDoors new), M.notMember (leDoor l) (gDoors old) ]

    traps = concat
      [ at (tpX t, tpY t + 0.3, tpZ t) s loud (vary i)
      | (i, now) <- M.toList (gTraps new), Just t <- [lvTraps lv V.!? i], let was = M.findWithDefault rearm i (gTraps old)
      , (s, loud) <- [ (TrapClick, 0.8) | now < was ] ++ [ (SpikesRise, 0.9) | Spikes <- [tpMake t], was < 0.4, now >= 0.4 ] ]

    -- A pack announces itself from far off.
    pack = take 1 [ c | m <- mobs new, mbLook m == LWolf, M.notMember (mbId m) before, c <- at (headAt (mobAt m)) WolfHowl 14 (vary 3) ]

    mobCues i a b
      | not (hostile (mbLook b)) = []
      | mbState b == Dead = if mbState a == Dead then [] else sound (hitOf l) 0.8 1 ++ sound (voiceOf l) 0.8 0.72
      | otherwise = concat
          [ if mbState a /= Dead && mbHealth b < mbHealth a then sound (hitOf l) 0.8 1 else []
          , case (mbState a, mbState b) of
              (Frozen _, Hunting) -> sound FrostBurst 0.6 1.3  -- breaking free
              (Dead, _) -> sound (voiceOf l) 0.9 0.85
              (Calm, Winding _) -> sound (voiceOf l) 0.9 1  -- a mimic, sprung
              -- Wraiths are silent until they strike, and mimics while they wait.
              (_, Hunting) | l == LWraith -> []
              (Calm, _) | l `elem` [LWraith, LMimic] -> []
              (Calm, Hunting) -> sound (voiceOf l) 0.9 1
              (Hunting, Winding _) -> sound (voiceOf l) 0.6 1.25
              (Winding _, Striking _) -> sound Swing 0.4 0.85
              (Hunting, Hunting) | beat 4 (realToFrac (mbAnim a)) /= beat 4 (realToFrac (mbAnim b)) -> sound (voiceOf l) 0.5 1
              -- Unaware monsters still stir now and then, audible through doors.
              (Calm, Calm) | beat 9 (gClock old * 5) /= beat 9 (gClock new * 5) -> sound (voiceOf l) 0.6 0.9
              _ -> [] ]
      where
        l = mbLook b
        sound s loud rate = at (headAt (mobAt b)) s loud (rate * vary i)
        beat :: Double -> Double -> Int
        beat every t = floor ((t + 2.7 * fromIntegral i) / every)

    spells = concat
      [ at (shX s, shY s, shZ s) (if drunk s then SpellDrunk else case shSpell s of Frostbind -> FrostBurst; _ -> FireBurst) 0.9 (vary 2) | s <- shotsHere old, shLife s > 0.1, not (any (sameShot s) (shotsHere new)), not (any (turned s) (shotsHere new)) ]
      ++ concat [ at (shX s, shY s, shZ s) CastFire 0.8 0.7 | s <- shotsHere new, not (shMine s), not (any (sameShot s) (shotsHere old)) ]
    -- Soaked up by an ironbound.
    drunk s = (shMine s || shWild s) && or [ mbCharged m && (mbX m - shX s) ^ (2 :: Int) + (mbZ m - shZ s) ^ (2 :: Int) < 2 && abs (mbY m - shY s) < 2.5 | m <- mobs new ]
    -- Knocked back by the player, rather than burst.
    turned a b = shMine b && not (shMine a) && (shDX a, shDY a, shDZ a) == (-(shDX b), -(shDY b), -(shDZ b))
    sameShot a b = shMine a == shMine b && (shDX a, shDY a, shDZ a) == (shDX b, shDY b, shDZ b)

voiceOf, hitOf :: Look -> Sound
voiceOf l = case l of LRat -> RatSqueak; LSkeleton -> BoneRattle; LGhoul -> GhoulMoan; LWolf -> WolfGrowl; LWraith -> WraithSigh; LMimic -> MimicSnarl; LCaller -> CallerChant; LIronbound -> IronGroan; _ -> LichWhisper
hitOf l = case crBody (creature l) of OfFlesh -> HitFlesh; OfBone -> HitBone; OfIron -> HitIron; OfMist -> voiceOf l
