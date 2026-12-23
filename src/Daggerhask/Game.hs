-- | Game state and rules. Everything here is pure: 'step' advances the game
-- by a time slice given the player's input.
module Daggerhask.Game
  ( World (..), buildWorld, level
  , Game (..), Player (..), Mob (..), MobState (..), Shot (..), Item (..), Screen (..), Quest (..), Armour (..), weaponName, armourName, DoorState (..)
  , Input (..), noInput, newGame, readSave, step, castTime, shotLife
  , doorOpenness, eyeHeight, charLevel, isNight, inDanger, sightline, blockedAt, choices, focusName, questLine
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf, minimumBy, partition)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Vector as V
import Text.Read (readMaybe)

import Daggerhask.Dungeon (buildCrypt)
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Overworld (buildWilds)
import Daggerhask.Sprites (Look (..), SwingDir (..), Weapon (..))
import Daggerhask.World

-- | Static levels, rebuilt from the seed rather than saved.
data World = World { wWilds, wCrypt :: Level }

buildWorld :: Int -> World
buildWorld seed = World buildWilds (buildCrypt seed)

level :: World -> Area -> Level
level w Wilds = wWilds w
level w Crypt = wCrypt w

-- | Body armour, from worst to best.
data Armour = Clothes | Leather | Chain | Plate
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Player = Player
  { plX, plY, plZ, plYaw, plPitch, plVelY, plBob :: !Float
  , plHealth, plMaxHealth, plFatigue, plMaxFatigue, plMagicka, plMaxMagicka :: !Float
  , plGold, plPotions :: !Int
  , plWeapon :: !Weapon
  , plArmour :: !Armour
  , plBlade, plAthletics, plDestruction :: !Float  -- ^ skills, rising with use
  } deriving (Eq, Show, Read)

data MobState = Calm | Hunting | Winding !Float | Striking !Float | Dead
  deriving (Eq, Show, Read)

data Mob = Mob
  { mbLook :: !Look, mbX, mbZ, mbHealth, mbAnim, mbYaw :: !Float, mbState :: !MobState }
  deriving (Eq, Show, Read)

data Shot = Shot { shX, shY, shZ, shDX, shDY, shDZ, shLife :: !Float, shMine :: !Bool }
  deriving (Eq, Show, Read)

data Item = Item { itLoot :: !Loot, itX, itZ :: !Float } deriving (Eq, Show, Read)

-- | Openness (0..1) and whether it is heading open.
data DoorState = DoorState !Float !Bool deriving (Eq, Show, Read)

data Screen = Title | Playing | Sheet | Automap | Talk String String (Maybe Service) | Slain | Victory
  deriving (Eq, Show, Read)

data Quest = Unasked | Seeking | Recovered | Rewarded deriving (Eq, Ord, Show, Read)

data Game = Game
  { gSeed :: !Int
  , gArea :: !Area
  , gPlayer :: !Player
  , gMobs :: M.Map Area [Mob]
  , gItems :: M.Map Area [Item]
  , gDoors :: M.Map Int DoorState
  , gShots :: [Shot]
  , gSwing :: Maybe (SwingDir, Float)  -- ^ direction and seconds elapsed
  , gCast :: Maybe Float               -- ^ seconds since a spell was cast, while the hand shows
  , gLog :: [(Float, String)]          -- ^ seconds left on screen, message
  , gScreen :: Screen
  , gClock :: !Float                   -- ^ minutes since midnight on day one
  , gHurt :: !Float                    -- ^ red flash, fading
  , gQuest :: Quest
  , gSeen :: S.Set (Int, Int)          -- ^ explored crypt cells
  , gRolls :: !Int                     -- ^ random numbers drawn so far
  } deriving (Eq, Show, Read)

data Input = Input
  { inForward, inStrafe :: !Float      -- ^ -1..1
  , inTurn, inLook :: !Float           -- ^ radians this step
  , inRun, inJump, inUse, inCast, inDrink :: !Bool
  , inSwing :: Maybe SwingDir
  , inSheet, inMap, inBack :: !Bool
  , inChoice :: Maybe Int
  }

noInput :: Input
noInput = Input 0 0 0 0 False False False False False Nothing False False False Nothing

newGame :: World -> Int -> Game
newGame world seed = Game
  { gSeed = seed, gArea = Wilds
  , gPlayer = Player { plX = x, plY = lvFloor (wWilds world) x z, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0, plBob = 0
                     , plHealth = 50, plMaxHealth = 50, plFatigue = 100, plMaxFatigue = 100, plMagicka = 40, plMaxMagicka = 40
                     , plGold = 20, plPotions = 1, plWeapon = IronSword, plArmour = Clothes, plBlade = 32, plAthletics = 25, plDestruction = 28 }
  , gMobs = M.fromList [ (a, [ Mob l mx mz (maxHealthOf l) (hash 3 i 0) 0 Calm | (i, (l, mx, mz)) <- zip [0 ..] (lvSpawns (level world a)) ]) | a <- areas ]
  , gItems = M.fromList [ (a, [ Item l ix iz | (l, ix, iz) <- lvLoot (level world a) ]) | a <- areas ]
  , gDoors = M.empty, gShots = [], gSwing = Nothing
  , gCast = Nothing, gLog = [], gScreen = Title, gClock = 9 * 60, gHurt = 0, gQuest = Unasked, gSeen = S.empty, gRolls = 0
  }
  where
    (x, z, yaw) = lvStart (wWilds world)
    areas = [minBound .. maxBound]

-- | Parse a saved game, filling in fields that older versions did not have.
readSave :: String -> Maybe Game
readSave s0 = readMaybe (foldl upgrade s0
  [ ("gCast = ", "Nothing, ", "gLog = ")
  , ("plWeapon = ", "IronSword, plArmour = Clothes, ", "plBlade = ") ])
  where
    -- If a field is missing, put it and its value in front of the next field.
    upgrade s (field, value, next)
      | field `isInfixOf` s = s
      | otherwise = insert s
      where
        insert t | next `isPrefixOf` t = field ++ value ++ t
        insert (c : t) = c : insert t
        insert [] = []

-- Queries --------------------------------------------------------------------

charLevel :: Player -> Int
charLevel p = 1 + max 0 (floor ((plBlade p + plAthletics p + plDestruction p - 85) / 10))

isNight :: Game -> Bool
isNight g = h < 5.5 || h > 20 where h = hourOf g

hourOf :: Game -> Float
hourOf g = let m = gClock g / 60 in m - 24 * fromIntegral (ffloor (m / 24))

eyeHeight :: Float
eyeHeight = 1.65

doorOpenness :: Game -> Int -> Float
doorOpenness g i = case M.lookup i (gDoors g) of Just (DoorState o _) -> o; Nothing -> 0

-- | Is a point inside a wall, building or closed door?
blockedAt :: World -> Game -> Float -> Float -> Bool
blockedAt world g x z = lvSolid lv x z || (gArea g == Crypt && V.any id (V.imap shut (lvDoors lv)))
  where
    lv = level world (gArea g)
    shut i d = abs (across d) < 0.2 && abs (along d) <= dHalf d && doorOpenness g i < 0.6
    across d = if dSpansX d then z - dZ d else x - dX d
    along d = if dSpansX d then x - dX d else z - dZ d

-- | Slide a body of some radius along walls; may climb at most 0.65 m.
slide :: World -> Game -> Float -> Float -> (Float, Float) -> (Float, Float) -> (Float, Float)
slide world g r y (x, z) (dx, dz) = (x', z')
  where
    lv = level world (gArea g)
    x' = if free (x + dx) z then x + dx else x
    z' = if free x' (z + dz) then z + dz else z
    free a b = and [ not (blockedAt world g p q) && lvFloor lv p q <= y + 0.65 | i <- [-r, 0, r], j <- [-r, 0, r], let p = a + i, let q = b + j ]

sightline :: World -> Game -> (Float, Float) -> (Float, Float) -> Bool
sightline world g (x0, z0) (x1, z1) = not (any blocked [1 .. n - 1])
  where
    n = max 1 (ceiling (sqrt ((x1 - x0) ^ (2 :: Int) + (z1 - z0) ^ (2 :: Int)) / 0.3)) :: Int
    blocked i = let t = fromIntegral i / fromIntegral n in blockedAt world g (x0 + (x1 - x0) * t) (z0 + (z1 - z0) * t)

maxHealthOf, damageOf, speedOf, armourOf :: Look -> Float
maxHealthOf l = case l of LRat -> 9; LSkeleton -> 24; LGhoul -> 34; LLich -> 80; _ -> 1000
damageOf l = case l of LRat -> 4; LSkeleton -> 8; LGhoul -> 10; LLich -> 12; _ -> 0
speedOf l = case l of LRat -> 3.4; LSkeleton -> 2.7; LGhoul -> 1.9; LLich -> 1.8; _ -> 0.9
armourOf l = case l of LRat -> 5; LSkeleton -> 15; LGhoul -> 5; LLich -> 25; _ -> 0

-- | Damage multiplier of a sword, and the share of damage armour lets through.
weaponPower :: Weapon -> Float
weaponPower w = case w of IronSword -> 1; SteelSword -> 1.25; SilverSword -> 1.6

armourLets :: Armour -> Float
armourLets a = case a of Clothes -> 1; Leather -> 0.85; Chain -> 0.7; Plate -> 0.55

weaponName :: Weapon -> String
weaponName w = case w of IronSword -> "Iron longsword"; SteelSword -> "Steel longsword"; SilverSword -> "Silver longsword"

armourName :: Armour -> String
armourName a = case a of Clothes -> "Travelling clothes"; Leather -> "Leather armour"; Chain -> "Chain mail"; Plate -> "Plate armour"

weaponPrice :: Weapon -> Int
weaponPrice w = case w of IronSword -> 10; SteelSword -> 70; SilverSword -> 180

armourPrice :: Armour -> Int
armourPrice a = case a of Clothes -> 5; Leather -> 45; Chain -> 120; Plate -> 260

hostile :: Look -> Bool
hostile l = l `elem` [LRat, LSkeleton, LGhoul, LLich]

nameOf :: Look -> String
nameOf l = case l of
  LRat -> "giant rat"; LSkeleton -> "skeletal warrior"; LGhoul -> "ghoul"; LLich -> "Veldrane the Unburied"
  LElder -> "Elder Maerwyn"
  LVillager n -> ["Tobin", "Ysolde", "Garrick", "Linnet", "Corwin", "Hesper"] !! (n `mod` 6)

-- Helpers --------------------------------------------------------------------

-- | Next pseudo-random number in [0,1).
roll :: Game -> (Float, Game)
roll g = (hash (gSeed g + 977) (gRolls g) 5, g { gRolls = gRolls g + 1 })

say :: String -> Game -> Game
say s g = g { gLog = take 4 ((5, s) : gLog g) }

onPlayer :: (Player -> Player) -> Game -> Game
onPlayer f g = g { gPlayer = f (gPlayer g) }

mobsHere :: Game -> [Mob]
mobsHere g = M.findWithDefault [] (gArea g) (gMobs g)

setMobs :: [Mob] -> Game -> Game
setMobs ms g = g { gMobs = M.insert (gArea g) ms (gMobs g) }

-- | Raise a skill, more slowly as it improves, and handle levelling up.
practise :: (Player -> Float) -> (Float -> Player -> Player) -> Float -> Game -> Game
practise get set amount g
  | charLevel p' > charLevel p = say ("You have reached level " ++ show (charLevel p') ++ "!") g { gPlayer = grown }
  | otherwise = g { gPlayer = p' }
  where
    p = gPlayer g
    p' = set (min 100 (get p + amount * (1 - get p / 110))) p
    grown = p' { plMaxHealth = plMaxHealth p' + 8, plHealth = plHealth p' + 8
               , plMaxMagicka = plMaxMagicka p' + 5, plMaxFatigue = plMaxFatigue p' + 5 }

distTo :: Player -> Float -> Float -> Float
distTo p x z = sqrt ((x - plX p) ^ (2 :: Int) + (z - plZ p) ^ (2 :: Int))

-- | Absolute angle between where the player faces and a point.
angleOff :: Player -> Float -> Float -> Float
angleOff p x z = abs (wrap (atan2 (x - plX p) (z - plZ p) - plYaw p))

wrap :: Float -> Float
wrap a = a - 2 * pi * fromIntegral (ffloor ((a + pi) / (2 * pi)))

-- Stepping -------------------------------------------------------------------

step :: World -> Float -> Input -> Game -> Game
step world dt inp g = case gScreen g of
  Title | inUse inp -> say "Seek out Elder Maerwyn at the crossroads." g { gScreen = Playing }
        | otherwise -> g
  Slain -> g
  Victory | inUse inp || inBack inp -> g { gScreen = Playing }
          | otherwise -> g
  Sheet | inSheet inp || inBack inp -> g { gScreen = Playing }
        | otherwise -> g
  Automap | inMap inp || inBack inp -> g { gScreen = Playing }
          | otherwise -> g
  Talk _ _ svc
    | Just n <- inChoice inp, Just s <- svc, (_, act) : _ <- drop (n - 1) (choices s g), n > 0 -> act world g { gScreen = Playing }
    | inUse inp || inBack inp -> g { gScreen = Playing }
    | otherwise -> g
  Playing
    | inSheet inp -> g { gScreen = Sheet }
    | inMap inp -> g { gScreen = Automap }
    | otherwise -> checkDeath . pickUp . explore . moveShots world dt . moveMobs world dt . fight world dt inp
                     . magic world inp . useThing world inp . moveDoors dt . movePlayer world dt inp . tick world dt $ g

tick :: World -> Float -> Game -> Game
tick world dt g = onPlayer rest g
  { gClock = gClock g + dt * 0.2
  , gHurt = max 0 (gHurt g - dt * 2)
  , gCast = case gCast g of Just t | t + dt < castTime -> Just (t + dt); _ -> Nothing
  , gLog = [ (t - dt, s) | (t, s) <- gLog g, t > dt ] }
  where
    rest p = p { plMagicka = min (plMaxMagicka p) (plMagicka p + dt * magickaRate p) }
    -- A trickle in a fight; from empty to full in ten seconds otherwise.
    magickaRate p = if inDanger world g then 0.5 else plMaxMagicka p / 10

-- | Is anything after the player? Monsters that have not noticed them do not
-- count, nor do distant pursuers that have lost sight of them.
inDanger :: World -> Game -> Bool
inDanger world g = any (not . shMine) (gShots g) || any threat (mobsHere g)
  where
    p = gPlayer g
    threat m = hostile (mbLook m) && mbState m `notElem` [Calm, Dead] && (d < 12 || d < 26 && seen)
      where
        d = distTo p (mbX m) (mbZ m)
        seen = sightline world g (mbX m, mbZ m) (plX p, plZ p)

movePlayer :: World -> Float -> Input -> Game -> Game
movePlayer world dt inp g = (if running then practise plAthletics (\v q -> q { plAthletics = v }) (dt * 0.05) else id) g { gPlayer = p' }
  where
    p = gPlayer g
    lv = level world (gArea g)
    yaw = wrap (plYaw p + inTurn inp)
    f = inForward inp; s = inStrafe inp
    len = sqrt (f * f + s * s)
    moving = len > 0.01
    running = moving && inRun inp && plFatigue p > 1
    speed = (if running then 5.5 + plAthletics p * 0.03 else 3.2) / max 1 len
    dx = (sin yaw * f + cos yaw * s) * speed * dt
    dz = (cos yaw * f - sin yaw * s) * speed * dt
    (x, z) = slide world g 0.35 (plY p) (plX p, plZ p) (dx, dz)
    ground = lvFloor lv x z
    gap = plY p - ground
    jumping = inJump inp && gap < 0.1 && plFatigue p > 5
    vel = if jumping then 4.4 else plVelY p
    airborne = vel > 0 || gap > 0.7
    (y, vel')
      | airborne = let v = vel - 12 * dt; q = plY p + v * dt in if q <= ground then (ground, 0) else (q, v)
      | otherwise = (plY p + (ground - plY p) * min 1 (dt * 14), 0)
    fatigue = plFatigue p + dt * (if running then -2.5 else if moving then 1 else 4) - (if jumping then 4 else 0)
    p' = p { plX = x, plZ = z, plY = y, plVelY = vel', plYaw = yaw
           , plPitch = max (-1.2) (min 1.2 (plPitch p + inLook inp))
           , plBob = if moving && not airborne then plBob p + dt * (if running then 11 else 7.5) else plBob p
           , plFatigue = max 0 (min (plMaxFatigue p) fatigue) }

moveDoors :: Float -> Game -> Game
moveDoors dt g = g { gDoors = M.map go (gDoors g) }
  where go (DoorState o opening) = DoorState (max 0 (min 1 (o + (if opening then 2 else -2) * dt))) opening

-- Interaction ----------------------------------------------------------------

data Target = AtDoor Int | AtPortal Portal | AtMob Mob

-- | The nearest usable thing in front of the player.
focus :: World -> Game -> Maybe Target
focus world g
  | null near = Nothing
  | otherwise = Just (snd (minimumBy (comparing fst) near))
  where
    p = gPlayer g
    lv = level world (gArea g)
    near = [ (d, t) | (x, z, reach, t) <- things, let d = distTo p x z, d < reach, angleOff p x z < 0.7 || d < 0.6 ]
    things = [ (dX d, dZ d, 2.8, AtDoor i) | gArea g == Crypt, (i, d) <- zip [0 ..] (V.toList (lvDoors lv)) ]
          ++ [ (ptX q, ptZ q, 3, AtPortal q) | q <- lvPortals lv ]
          ++ [ (mbX m, mbZ m, 3, AtMob m) | m <- mobsHere g, not (hostile (mbLook m)) ]

focusName :: World -> Game -> Maybe String
focusName world g = case focus world g of
  Just (AtPortal q) -> Just (ptName q)
  Just (AtMob m) -> Just (nameOf (mbLook m))
  Just (AtDoor _) -> Just "Door"
  Nothing -> Nothing

useThing :: World -> Input -> Game -> Game
useThing world inp g
  | not (inUse inp) = g
  | otherwise = case focus world g of
      Nothing -> g
      Just (AtDoor i) -> case M.lookup i (gDoors g) of
        Just (DoorState o True) | not (inDoorway i) -> g { gDoors = M.insert i (DoorState o False) (gDoors g) }
        Just (DoorState _ True) -> say "Something blocks the door." g
        Just (DoorState o False) -> g { gDoors = M.insert i (DoorState o True) (gDoors g) }
        Nothing -> g { gDoors = M.insert i (DoorState 0 True) (gDoors g) }
      Just (AtMob m) -> talkTo (mbLook m) g
      Just (AtPortal q) -> enter q
  where
    inDoorway i = let d = lvDoors (level world (gArea g)) V.! i
                  in any (\(x, z) -> abs (x - dX d) < 0.9 && abs (z - dZ d) < 0.9)
                       ((plX (gPlayer g), plZ (gPlayer g)) : [ (mbX m, mbZ m) | m <- mobsHere g, mbState m /= Dead ])
    enter q = case ptService q of
      EnterCrypt -> say "The air turns cold and stale." (travel Crypt (lvStart (wCrypt world)))
      LeaveCrypt -> say "You step out into the open air." (travel Wilds (outside (wWilds world)))
      House | isNight g -> say "The door is barred for the night." g
            | otherwise -> say "The door is locked. Nobody answers." g
      s -> g { gScreen = Talk (ptName q) (greeting s) (Just s) }
    outside lv = case [ q | q <- lvPortals lv, ptService q == EnterCrypt ] of
      (q : _) -> (ptX q, ptZ q - 1.6, pi)
      [] -> lvStart lv
    travel a (x, z, yaw) = onPlayer (\p -> p { plX = x, plZ = z, plY = lvFloor (level world a) x z, plYaw = yaw, plPitch = 0, plVelY = 0 })
                             g { gArea = a, gShots = [], gSwing = Nothing, gCast = Nothing }

greeting :: Service -> String
greeting s = case s of
  Tavern -> "A low fire, a sour smell of ale. \"Bed's clean enough. Mostly.\""
  Store -> "Blades on the wall, mail on a stand, stoppered glass on the shelves. \"Going up to the crypt? Not dressed like that.\""
  Temple -> "A single flame burns without smoke. The acolyte looks over your wounds."
  _ -> ""

-- | Numbered options offered by a service.
choices :: Service -> Game -> [(String, World -> Game -> Game)]
choices s g = case s of
  Tavern -> [("Rest until morning (8 gold)", \_ -> pay 8 sleep), leave]
  Store -> [("Healing potion (15 gold)", \_ -> pay 15 (say "You pocket the potion." . onPlayer (\p -> p { plPotions = plPotions p + 1 })))]
    ++ [ (weaponName w ++ ", +" ++ percent (weaponPower w - 1) ++ " damage (" ++ show (weaponPrice w) ++ " gold)"
         , \_ -> pay (weaponPrice w) (say ("You buckle on the " ++ map toLower (weaponName w) ++ ".") . onPlayer (\p -> p { plWeapon = w })))
       | w <- [minBound .. maxBound], w > plWeapon p0 ]
    ++ [ (armourName a ++ ", blocks " ++ percent (1 - armourLets a) ++ " (" ++ show (armourPrice a) ++ " gold)"
         , \_ -> pay (armourPrice a) (say ("You put on the " ++ map toLower (armourName a) ++ ".") . onPlayer (\p -> p { plArmour = a })))
       | a <- [minBound .. maxBound], a > plArmour p0 ]
    ++ [leave]
  Temple -> [("Be healed (" ++ show healCost ++ " gold)", \_ -> pay healCost (say "Warmth spreads through you." . onPlayer (\p -> p { plHealth = plMaxHealth p }))), leave]
  _ -> [leave]
  where
    leave = ("Leave", const id)
    percent x = show (round (x * 100) :: Int) ++ "%"
    p0 = gPlayer g
    healCost = ceiling ((plMaxHealth p0 - plHealth p0) / 5) :: Int
    pay n act h
      | plGold (gPlayer h) >= n = act (onPlayer (\p -> p { plGold = plGold p - n }) h)
      | otherwise = say "You cannot afford that." h
    sleep h = say "You wake at first light, rested." (onPlayer refresh h { gClock = nextMorning (gClock h) })
    refresh p = p { plHealth = plMaxHealth p, plFatigue = plMaxFatigue p, plMagicka = plMaxMagicka p }
    nextMorning t = fromIntegral (ffloor ((t - 420) / 1440) + 1) * 1440 + 420

talkTo :: Look -> Game -> Game
talkTo LElder g = case gQuest g of
  Unasked -> talk "\"You carry a sword, so perhaps you'll listen. Veldrane lies in the crypt north of here, and he does not lie still. He has taken the Ashen Chalice from our chapel. Bring it back to me, and what gold the village has is yours.\"" g { gQuest = Seeking }
  Seeking -> talk "\"The road north leads straight to the crypt. He will be in the deepest chamber, furthest from the light.\"" g
  Recovered -> say "You receive 200 gold." (onPlayer (\p -> p { plGold = plGold p + 200 }) g { gQuest = Rewarded, gScreen = Victory })
  Rewarded -> talk "\"Harrowmere sleeps soundly, thanks to you.\"" g
  where talk s h = h { gScreen = Talk (nameOf LElder) s Nothing }
talkTo l g = g' { gScreen = Talk (nameOf l) (rumours !! min (length rumours - 1) (floor (r * fromIntegral (length rumours)))) Nothing }
  where
    (r, g') = roll g
    rumours =
      [ "\"The Drowned Lantern has beds, west side of the crossroads. Don't ask how it got the name.\""
      , "\"Oswin sells steel and mail across from the tavern. There's silver too, if you've the coin.\""
      , "\"Skeletons turn a clumsy blade. Take your time, or practise on the rats.\""
      , "\"A downward chop hits hardest, but it's the easiest to dodge.\""
      , "\"Lights up at the crypt again last night. The elder is beside herself.\""
      , "\"The chapel will close your wounds, for a coin or two.\"" ]

-- | Seconds a spell flies before fizzling out.
shotLife :: Float
shotLife = 3

-- | How long the casting hand stays on screen.
castTime :: Float
castTime = 0.5

magic :: World -> Input -> Game -> Game
magic world inp g = drink (cast g)
  where
    p = gPlayer g
    cast h | not (inCast inp) = h
           | plMagicka p < 8 = say "You do not have enough magicka." h
           | otherwise = practise plDestruction (\v q -> q { plDestruction = v }) 0.8
               (onPlayer (\q -> q { plMagicka = plMagicka q - 8 }) h { gShots = bolt : gShots h, gCast = Just 0 })
    bolt = Shot hx hy hz ((ax - hx) * k) ((ay - hy) * k) ((az - hz) * k) shotLife True
      where k = 13 / sqrt ((ax - hx) ^ (2 :: Int) + (ay - hy) ^ (2 :: Int) + (az - hz) ^ (2 :: Int))
    lv = level world (gArea g)
    (sy, cy, sp, cp) = (sin (plYaw p), cos (plYaw p), sin (plPitch p), cos (plPitch p))
    -- A point ahead of the eye, offset right and up as fractions of the depth.
    ahead d r u = ( plX p + d * (sy * cp + r * cy - u * sy * sp), plY p + eyeHeight + d * (sp + u * cp)
                  , plZ p + d * (cy * cp - r * sy - u * cy * sp) )
    -- The hand is drawn at the lower left; stay on the near side of any wall.
    reach = case [ d | d <- [0.8, 0.6, 0.4, 0.2], let (x, _, z) = ahead d (-0.29) (-0.17)
                 , not (blockedAt world g x z), sightline world g (plX p, plZ p) (x, z) ] of
      (d : _) -> d
      [] -> 0
    (hx, hy, hz) = ahead reach (-0.29) (-0.17)
    -- Aim at whatever is under the crosshair, so the bolt lands there.
    (ax, ay, az) = ahead (max (reach + 1) aimed) 0 0
    aimed = case [ d | i <- [1 .. 120 :: Int], let d = fromIntegral i * 0.25, let (x, y, z) = ahead d 0 0
                 , blockedAt world g x z || y < lvFloor lv x z || y > lvCeil lv x z || not (null (struckAt lv g x y z)) ] of
      (d : _) -> d
      [] -> 30
    drink h | not (inDrink inp) = h
            | plPotions p < 1 = say "You have no potions." h
            | otherwise = say "You drink a healing potion." (onPlayer (\q -> q { plPotions = plPotions q - 1, plHealth = min (plMaxHealth q) (plHealth q + 30) }) h)

-- Combat ---------------------------------------------------------------------

swingTime, impactTime :: Float
swingTime = 0.42
impactTime = 0.2

fight :: World -> Float -> Input -> Game -> Game
fight world dt inp g = case gSwing g of
  Nothing | Just d <- inSwing inp, plFatigue (gPlayer g) >= 2 ->
              onPlayer (\q -> q { plFatigue = plFatigue q - 2 }) g { gSwing = Just (d, 0) }
          | otherwise -> g
  Just (d, t)
    | t < impactTime && t' >= impactTime -> strike d next
    | otherwise -> next
    where
      t' = t + dt
      next = g { gSwing = if t' >= swingTime then Nothing else Just (d, t') }
  where
    p = gPlayer g
    strike d h = case partition inReach (zip [0 :: Int ..] (mobsHere h)) of
      ([], _) -> h
      (hits, _) ->
        let (i, m) = minimumBy (comparing (\(_, q) -> distTo p (mbX q) (mbZ q))) hits
            (r1, h1) = roll h; (r2, h2) = roll h1
            (accuracy, power) = case d of SwingDown -> (-10, 1.35); SwingUp -> (12, 0.8); _ -> (0, 1)
            chance = (plBlade p + 35 + accuracy - armourOf (mbLook m)) / 100
            dmg = (4 + 7 * r2) * power * weaponPower (plWeapon p) * (1 + plBlade p / 150)
        in if r1 < chance
             then practise plBlade (\v q -> q { plBlade = v }) 0.9 (damageMob i dmg h2)
             else say "You miss." (practise plBlade (\v q -> q { plBlade = v }) 0.2 (rouse i h2))
    inReach (_, m) = mbState m /= Dead && hostile (mbLook m) && distTo p (mbX m) (mbZ m) < 2.7
      && angleOff p (mbX m) (mbZ m) < 0.65 && sightline world g (plX p, plZ p) (mbX m, mbZ m)
    rouse i h = setMobs [ if j == i && mbState m == Calm then m { mbState = Hunting } else m | (j, m) <- zip [0 ..] (mobsHere h) ] h

damageMob :: Int -> Float -> Game -> Game
damageMob i dmg g = foldr say (setMobs (map snd results) g) [ "You have slain " ++ article (mbLook m) ++ "." | (True, m) <- results ]
  where
    results = [ if j == i && mbState m /= Dead then hit m else (False, m) | (j, m) <- zip [0 ..] (mobsHere g) ]
    hit m | mbHealth m <= dmg = (True, m { mbHealth = 0, mbState = Dead })
          | otherwise = (False, m { mbHealth = mbHealth m - dmg, mbState = case mbState m of Winding t -> Winding (t + 0.15); Calm -> Hunting; s -> s })
    article l = if l == LLich then nameOf l else "a " ++ nameOf l

hurtPlayer :: Float -> Game -> Game
hurtPlayer raw g = onPlayer (\p -> p { plHealth = max 0 (plHealth p - dmg) }) g { gHurt = min 1 (gHurt g + 0.35 + dmg / 30) }
  where dmg = raw * armourLets (plArmour (gPlayer g))

moveMobs :: World -> Float -> Game -> Game
moveMobs world dt g0 = foldl act g0 (zip [0 ..] (mobsHere g0))
  where
    act g (i, m0)
      | mbState m0 == Dead || d > 60 = g
      | hostile l = hunt
      | otherwise = wander
      where
        -- An earlier mob's turn never changes this one, so m0 is current.
        l = mbLook m0
        m = m0 { mbAnim = mbAnim m0 + dt }
        p = gPlayer g
        d = distTo p (mbX m) (mbZ m)
        lv = level world (gArea g)
        put q = setMobs [ if j == i then q else o | (j, o) <- zip [0 :: Int ..] (mobsHere g) ]
        sees = d < 15 && sightline world g (mbX m, mbZ m) (plX p, plZ p)
        levelWith = abs (lvFloor lv (mbX m) (mbZ m) - plY p) < 1.6
        walk yaw speed q =
          let to = slide world g 0.35 (lvFloor lv (mbX q) (mbZ q)) (mbX q, mbZ q) (sin yaw * speed * dt, cos yaw * speed * dt)
              crowded (x, z) = or [ mbState o /= Dead && (mbX o - x) ^ (2 :: Int) + (mbZ o - z) ^ (2 :: Int) < 0.5
                                  | (j, o) <- zip [0 ..] (mobsHere g), j /= i ]
              (x', z') = if crowded to && not (crowded (mbX q, mbZ q)) then (mbX q, mbZ q) else to
          in q { mbX = x', mbZ = z', mbYaw = yaw }
        toPlayer = atan2 (plX p - mbX m) (plZ p - mbZ m)
        hunt = case mbState m of
          Calm | sees && d < 12 -> put m { mbState = Hunting } g
               | otherwise -> put m { mbAnim = mbAnim m0 } g
          Hunting
            | d < 1.9 && levelWith && sees -> put m { mbState = Winding 0.45 } g
            | l == LLich && sees && d > 4 && d < 14 && fracOf (mbAnim m / 2.6) < dt / 2.6 -> put m g { gShots = hex : gShots g }
            | d > 26 -> put m { mbState = Calm } g
            | d < 1.3 -> put m g
            | otherwise -> put (walk toPlayer (speedOf l) m) g
          Winding t
            | t > dt -> put m { mbState = Winding (t - dt) } g
            | d < 2.4 && levelWith ->
                let (r1, g1) = roll (put m { mbState = Striking 0.5 } g); (r2, g2) = roll g1
                in if r1 < 0.78 - plAthletics p / 300 then hurtPlayer (damageOf l * (0.5 + r2)) g2 else say "You dodge the blow." g2
            | otherwise -> put m { mbState = Striking 0.4 } g
          Striking t
            | t > dt -> put m { mbState = Striking (t - dt) } g
            | otherwise -> put m { mbState = Hunting } g
          Dead -> g
        hex = let k = 8 / max 0.1 d; y = lvFloor lv (mbX m) (mbZ m) + 1.5
              in Shot (mbX m) y (mbZ m) ((plX p - mbX m) * k) ((plY p + 1.3 - y) * k) ((plZ p - mbZ m) * k) shotLife False
        wander
          | l == LElder || d < 3 = put m { mbAnim = 0 } g
          | otherwise =
              -- Pick a new heading every few seconds; stand still a third of the time.
              let beat = ffloor (mbAnim m / 4) + i * 57
                  yaw = hash 881 beat i * 2 * pi
                  home = atan2 (256 - mbX m) (256 - mbZ m)
                  far = abs (mbX m - 256) > 50 || abs (mbZ m - 256) > 60
              in if hash 882 beat i < 0.33 then put m g else put (walk (if far then home else yaw) (speedOf l) m) g

fracOf :: Float -> Float
fracOf x = x - fromIntegral (ffloor x)

moveShots :: World -> Float -> Game -> Game
moveShots world dt g0 = foldl go g0 { gShots = [] } (gShots g0)
  where
    lv = level world (gArea g0)
    go g s
      | shLife s <= 0 || blockedAt world g x z || y < lvFloor lv x z || y > lvCeil lv x z = g
      | shMine s, i : _ <- struckAt lv g x y z = damageMob i dmg g'
      | not (shMine s), distTo p x z < 0.6, y > plY p, y < plY p + 2 = hurtPlayer (6 + 8 * r) g'
      | otherwise = g { gShots = s { shX = x, shY = y, shZ = z, shLife = shLife s - dt } : gShots g }
      where
        p = gPlayer g
        x = shX s + shDX s * dt; y = shY s + shDY s * dt; z = shZ s + shDZ s * dt
        (r, g') = roll g
        dmg = 9 + 9 * r + plDestruction p / 8

-- | Living monsters whose bodies contain a point.
struckAt :: Level -> Game -> Float -> Float -> Float -> [Int]
struckAt lv g x y z =
  [ i | (i, m) <- zip [0 ..] (mobsHere g), hostile (mbLook m), mbState m /= Dead
  , (mbX m - x) ^ (2 :: Int) + (mbZ m - z) ^ (2 :: Int) < 0.45
  , let h = y - lvFloor lv (mbX m) (mbZ m), h > -0.1, h < (if mbLook m == LRat then 1.1 else 2.1) ]

pickUp :: Game -> Game
pickUp g = foldl collect g { gItems = M.insert (gArea g) rest (gItems g) } taken
  where
    p = gPlayer g
    (taken, rest) = partition (\i -> distTo p (itX i) (itZ i) < 1) (M.findWithDefault [] (gArea g) (gItems g))
    collect h i = case itLoot i of
      LootGold n -> say ("You find " ++ show n ++ " gold.") (onPlayer (\q -> q { plGold = plGold q + n }) h)
      LootPotion -> say "You find a healing potion." (onPlayer (\q -> q { plPotions = plPotions q + 1 }) h)
      LootRelic -> say "You have the Ashen Chalice! Return to the elder." h { gQuest = Recovered }

-- | Mark crypt cells near the player as seen, for the automap.
explore :: Game -> Game
explore g
  | gArea g /= Crypt || S.member (cx, cz) (gSeen g) && S.member (cx + 1, cz + 2) (gSeen g) = g
  | otherwise = g { gSeen = foldr S.insert (gSeen g) [ (cx + i, cz + j) | i <- [-2 .. 2], j <- [-2 .. 2] ] }
  where
    p = gPlayer g
    cx = ffloor (plX p / 2.5); cz = ffloor (plZ p / 2.5)

checkDeath :: Game -> Game
checkDeath g = if plHealth (gPlayer g) <= 0 then g { gScreen = Slain } else g

questLine :: Game -> String
questLine g = case gQuest g of
  Unasked -> "Speak with Elder Maerwyn at the crossroads."
  Seeking -> "Recover the Ashen Chalice from the crypt to the north."
  Recovered -> "Return the Ashen Chalice to Elder Maerwyn."
  Rewarded -> "The Ashen Chalice is home. Harrowmere is grateful."
