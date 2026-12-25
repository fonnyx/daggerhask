-- | Spells, and whatever flies through the air.
module Daggerhask.Game.Magic
  ( shotLife, castTime, castCooldown, spellName, spellCost, magickaCap, potionStrength, healingPace, revealed, warded, blinkCost, blinkFlash
  , blink, spend, setMark, recall, magic, moveShots
  ) where

import Prelude hiding (cos, sin)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V

import Daggerhask.Game.Combat
import Daggerhask.Game.Creatures
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..))
import Daggerhask.Trig (cos, sin)
import Daggerhask.World

-- | Seconds a spell flies before fizzling out.
shotLife :: Float
shotLife = 3

-- | Metres a second. Fire thrown by monsters is slower.
boltSpeed :: Float
boltSpeed = 13

-- | How long the casting hand stays on screen.
castTime :: Float
castTime = 0.5

-- | Seconds from casting one spell until the next can be cast.
castCooldown :: Float
castCooldown = 1

spellName :: Spell -> String
spellName s = case s of TrueSight -> "True Sight"; _ -> show s

-- | How far the player has come in mysticism, from 0 on setting out to 1.
mastery :: Player -> Float
mastery p = max 0 ((plMysticism p - 28) / 72)

-- | Magicka used by a casting. Recall gets cheaper with skill.
spellCost :: Player -> Spell -> Float
spellCost p s = case s of Firebolt -> 8; Frostbind -> 12; TrueSight -> 15; Recall -> 20 - 10 * mastery p

-- | The most magicka the player can have now. True Sight keeps hold of what it
-- cost for as long as it lasts, or the quick refill would make it free.
magickaCap :: Player -> Float
magickaCap p = plMaxMagicka p - (if plSight p then spellCost p TrueSight else 0)

-- | Does True Sight show the player this creature? It reaches through walls
-- and disguises, as far as 'sightReach'.
revealed :: Game -> Mob -> Bool
revealed g m = plSight p && mbState m /= Dead && distTo p (mobAt m) < sightReach p where p = gPlayer g

-- | How far True Sight shows creatures, in metres, growing with skill.
sightReach :: Player -> Float
sightReach p = 30 + 30 * mastery p

-- | Does this creature soak up spells? An ironbound does, unless its visor is
-- open: while it reels from a blow turned aside, or is caught in ice then.
warded :: Mob -> Bool
warded m = mbLook m == LIronbound && case mbState m of Reeling _ -> False; Frozen _ -> False; _ -> True

-- | Seconds that Frostbind holds a creature, growing with skill.
frostTime :: Player -> Float
frostTime p = 3 + plDestruction p / 50

-- | Magicka used by a blink.
blinkCost :: Float
blinkCost = 8

-- | Seconds from one blink until the next, whatever else is cast.
blinkCooldown :: Float
blinkCooldown = 1

-- | How strong the flash of the last blink still is, from 1 down to 0.
blinkFlash :: Game -> Float
blinkFlash g = max 0 (1 - 4 * (blinkCooldown - gBlink g))

-- | How far a blink goes, in metres, if nothing is in the way. It grows with
-- skill.
blinkReach :: Player -> Float
blinkReach p = 6 + 3 * mastery p

-- | Where a blink the way the player is moving, or else forwards, would end.
-- It passes creatures, but goes round or stops at whatever a walker would.
blinkTo :: World -> Input -> Game -> (Float, Float, Float)
blinkTo world inp g = iterate stride (plX p, plY p, plZ p) !! strides
  where
    p = gPlayer g
    strides = ceiling (blinkReach p / 0.15) :: Int
    (f, s) = if abs (inForward inp) + abs (inStrafe inp) < 0.01 then (1, 0) else (inForward inp, inStrafe inp)
    k = blinkReach p / fromIntegral strides / sqrt (f * f + s * s)
    (sy, cy) = (sin (plYaw p), cos (plYaw p))
    along = ((sy * f + cy * s) * k, (cy * f - sy * s) * k)
    -- Follow the ground, but leave ledges level and fall afterwards.
    stride (x, y, z) =
      let (x', z') = slide world g 0.35 freely y (x, z) along
          ground = footing world g y x' z'
      in (x', if y - ground < 0.7 then ground else y, z')

-- | Jump out of harm's way. It breaks a fall, too. Holding the key blinks again whenever that is
-- possible, but only pressing it says why it is not.
blink :: World -> Input -> Game -> Game
blink world inp g
  | not (inBlink inp || inBlinkHeld inp) || gBlink g > 0 = g
  | plMagicka p < blinkCost = refuse "You do not have enough magicka."
  | distTo p (x, y, z) < 1 = refuse "There is no room to blink."
  | otherwise = learn
      g { gBlink = blinkCooldown, gPlayer = p { plX = x, plY = y, plZ = z, plVelY = 0, plMagicka = plMagicka p - blinkCost } }
  where
    p = gPlayer g
    refuse s = if inBlink inp then say s g else g
    -- Dodging teaches something. Hurrying along an empty road does not, or it
    -- would be the quickest way to gain levels.
    learn | inDanger world g = studyMysticism
          | otherwise = id
    (x, y, z) = blinkTo world inp g

-- | Learn from a spell well used. Bolts are destruction, and the rest are
-- mysticism.
studyDestruction, studyMysticism :: Game -> Game
studyDestruction = practise plDestruction (\v q -> q { plDestruction = v }) 0.28
studyMysticism = practise plMysticism (\v q -> q { plMysticism = v }) 0.8

-- | Pay for a spell and learn from it. Bolts teach nothing until they hit
-- something; see 'moveShots'.
spend :: Spell -> Game -> Game
spend s g = (if s `elem` [Firebolt, Frostbind] then id else studyMysticism)
  (onPlayer (\q -> q { plMagicka = plMagicka q - spellCost q s }) g { gCast = Just 0 })

setMark :: Game -> Game
setMark g = say ("You set your mark: " ++ placeName g ++ ".") g { gMark = Just (Mark (gArea g) (plX p) (plY p) (plZ p) (plYaw p) (placeName g)) }
  where p = gPlayer g

-- | Go back to a mark. Like setting out on a journey, it cannot be done with
-- enemies about.
recall :: World -> Mark -> Game -> Game
recall world k g
  | inDanger world g = say "You cannot recall with enemies about." g
  | otherwise = say ("You are back at your mark: " ++ mkName k ++ ".") $ peopled $ spend Recall $
      onPlayer (\p -> p { plX = mkX k, plY = mkY k, plZ = mkZ k, plYaw = mkYaw k, plPitch = 0, plVelY = 0 })
        (dropShots g) { gArea = mkArea k, gWish = Nothing, gSwing = Nothing, gBlink = blinkCooldown, gDoors = foldr open (gDoors g) (zip [0 ..] (V.toList (lvDoors (level world (mkArea k))))) }
  where
    -- A door shut since on the very spot would hold the player fast.
    -- Bars never come down again, and nobody can have been inside a secret door
    -- that they had not found.
    open (i, d) | inDoorway d (mkX k, mkY k, mkZ k), case dMake d of Hinged -> True; Secret _ _ -> M.member i (gDoors g); _ -> False = M.insert i (DoorState 1 True)
                | otherwise = id

magic :: World -> Input -> Game -> Game
magic world inp g0 = drink (cast g)
  where
    g | inSpell inp = say (spellName next ++ " readied.") (onPlayer (\q -> q { plSpell = next }) g0)
      | otherwise = g0
    next = let s = plSpell (gPlayer g0) in if s == maxBound then minBound else succ s
    p = gPlayer g
    spell = plSpell p
    cast h | not (inCast inp) || gCast h /= Nothing = h
           | spell == TrueSight, plSight p = say "Your sight returns to normal." (onPlayer (\q -> q { plSight = False }) h { gCast = Just 0 })
           | plMagicka p < spellCost p spell = say "You do not have enough magicka." h
           | spell == Recall, Just k <- gMark h = h { gScreen = Talk "Recall" ("You feel the pull of your mark: " ++ mkName k ++ ".") (Just MarkMenu) }
           | otherwise = work (spend spell h)
    work h = case spell of
      TrueSight -> say "Nothing can hide from you." (onPlayer (\q -> q { plSight = True }) h)
      Recall -> setMark h
      _ -> h { gShots = bolt : gShots h }
    bolt = Shot hx hy hz ((ax - hx) * k) ((ay - hy) * k) ((az - hz) * k) shotLife False spell (gSelf g) (gArea g) True
      where k = boltSpeed / sqrt ((ax - hx) ^ (2 :: Int) + (ay - hy) ^ (2 :: Int) + (az - hz) ^ (2 :: Int))
    (sy, cy, sp, cp) = (sin (plYaw p), cos (plYaw p), sin (plPitch p), cos (plPitch p))
    -- A point ahead of the eye, offset right and up as fractions of the depth.
    ahead d r u = ( plX p + d * (sy * cp + r * cy - u * sy * sp), plY p + eyeHeight + d * (sp + u * cp)
                  , plZ p + d * (cy * cp - r * sy - u * cy * sp) )
    -- The hand is drawn at the lower left; stay on the near side of any wall.
    reach = case [ d | d <- [0.8, 0.6, 0.4, 0.2], let (x, y, z) = ahead d (-0.29) (-0.17)
                 , not (stopsBolt world g x y z), sightline world g (plX p, plY p + eyeHeight, plZ p) (x, y, z) ] of
      (d : _) -> d
      [] -> 0
    (hx, hy, hz) = ahead reach (-0.29) (-0.17)
    -- Aim at whatever is under the crosshair, so the bolt lands there.
    (ax, ay, az) = ahead (max (reach + 1) aimed) 0 0
    aimed = case [ d | i <- [1 .. 120 :: Int], let d = fromIntegral i * 0.25, let (x, y, z) = ahead d 0 0
                 , stopsBolt world g x y z || not (null (struckAt g x y z)) ] of
      (d : _) -> d
      [] -> 30
    drink h | not (inDrink inp) = h
            | plPotions p < 1 = say "You have no potions." h
            | otherwise = say "You drink a healing potion." (onPlayer (\q -> q { plPotions = plPotions q - 1, plHealing = plHealing q + potionStrength }) h)

-- | The health that a potion gives, and how much of it comes each second. One
-- drunk on top of another works after it, and no faster, so that potions help
-- those who see trouble coming more than those already in it.
potionStrength, healingPace :: Float
potionStrength = 30
healingPace = 3

-- | In steps short enough that nothing thin is skipped over.
moveShots :: World -> Float -> Game -> Game
moveShots world dt g = iterate (flight world (dt / fromIntegral n)) g !! n
  where n = max 1 (ceiling (dt * boltSpeed / 0.2)) :: Int

flight :: World -> Float -> Game -> Game
flight world dt g0 = foldl (\g s -> asEach (take 1 (thrower g s)) (fly s) g) g0 { gShots = [] } (gShots g0)
  where
    -- As whoever threw it, for their skill and what they learn. Failing that,
    -- as someone who is there to see it.
    thrower g s = [ k | k <- [shFrom s], k `elem` party g ] ++ livingIn (shArea s) g
    fly s g
      | shLife s <= 0 || stopsBolt world spot x y z = g
      | i : _ <- struck, any warded (take 1 (drop i (mobsHere spot))) = there
          ((if shMine s then studyDestruction . say "The ironbound drinks your spell." else sayHere "The ironbound drinks the fire.")
            . changed i (\m -> m { mbCharged = True, mbState = if mbState m == Calm then Hunting else mbState m })) g
      | shMine s, i : _ <- struck = studyDestruction $ case shSpell s of
          Firebolt -> there (damageMob i dmg) g'
          Frostbind -> there (changed i (\m -> m { mbState = Frozen (frostTime p) })) g
          _ -> g  -- the others are not thrown
      | i : _ <- struck = there (damageMob i burn) g'
      | not (shMine s), k : _ <- filter reached (livingIn (shArea s) g) = asEach [k] scorch g
      | otherwise = g { gShots = s { shX = x, shY = y, shZ = z, shLife = shLife s - dt } : gShots g }
      where
        p = gPlayer g
        there = asIn (shArea s)
        spot = g { gArea = shArea s }  -- only to look at
        changed i f h = setMobs [ if j == i then f m else m | (j, m) <- zip [0 ..] (mobsHere h) ] h
        x = shX s + shDX s * dt; y = shY s + shDY s * dt; z = shZ s + shDZ s * dt
        -- Fire from traps flies at chest height, and is wide enough to catch
        -- rats as well. Sorcerers take care not to hit their own side.
        struck | shMine s = struckAt spot x y z
               | shWild s = struckAt spot x (y - 0.4) z
               | otherwise = []
        reached k = let q = playerOf k g in distTo q (x, y, z) < 0.6 && y > plY q && y < plY q + 2
        (r, g') = roll g
        dmg = 9 + 9 * r + plDestruction p / 8
        burn = (6 + 8 * r) * menace spot
        -- As the one it hits.
        scorch h = case guardAgainst (plX q - shDX s) (plZ q - shDZ s) h of
          TimedBlock -> say "You knock the fire back." (jolt 2 h { gShots = Shot x y z (-(shDX s)) (-(shDY s)) (-(shDZ s)) shotLife False (shSpell s) (gSelf h) (shArea s) True : gShots h })
          HeldBlock -> takeOnGuard 0.8 burn (snd (roll h))  -- steel does little against flames
          Unguarded -> hurtPlayer burn (snd (roll h))
          where q = gPlayer h

-- | Living monsters whose bodies contain a point.
struckAt :: Game -> Float -> Float -> Float -> [Int]
struckAt g x y z =
  [ i | (i, m) <- zip [0 ..] (mobsHere g), hostile (mbLook m), mbState m /= Dead
  , (mbX m - x) ^ (2 :: Int) + (mbZ m - z) ^ (2 :: Int) < 0.45
  , let h = y - mbY m, h > -0.1, h < bodyHeight m ]
