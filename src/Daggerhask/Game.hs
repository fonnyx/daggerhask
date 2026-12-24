-- | Game state and rules. Everything here is pure: 'step' advances the game
-- by a time slice given the player's input.
module Daggerhask.Game
  ( World (..), buildWorld, worldFor, level
  , Job (..), JobState (..), jobOnOffer, objective, cryptName, whereabouts
  , Dest (..), destinations, journey, afterDark
  , Game (..), Player (..), Mob (..), MobState (..), Shot (..), Item (..), Screen (..), Quest (..), Armour (..), Spell (..), Mark (..), placeName, spellName, spellCost, blinkCost, blinkFlash, magickaCap, revealed, warded, weaponName, armourName, weaponStats, DamageType (..), damageType, weakness, swingTime, carried, DoorState (..)
  , Guard (..), guardRest, guardWindow, Flow (..), noFlow, followPace, followWindow, committed
  , Input (..), noInput, Drag (..), noDrag, strokes, steering, newGame, cryptLayout, themeAt, airOf, mobsIn, readSave, step, castTime, castCooldown, shotLife
  , doorOpenness, known, charted, waterOver, trapKnown, spikesOut, rearm, eyeHeight, charLevel, isNight, inDanger, casting, chanting, playerAt, mobAt, headAt, between, sightline, blockedAt, hostile, fracOf, windUp, riteTime, reelTime, wolfRetreat, wolvesBold, choices, focusName, questLine
  ) where

import Data.Char (toLower, toUpper)
import Data.List (isInfixOf, isPrefixOf, minimumBy, partition, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Vector as V
import Text.Read (readMaybe)

import Daggerhask.Dungeon (CryptSpec (..), Goal (..), buildCrypt)
import Daggerhask.Interior (Room (..), buildIndoors, roomAt, roomBehind)
import Daggerhask.Noise (ffloor, hash, hashI)
import Daggerhask.Overworld (arrival, buildWilds, folkOf)
import Daggerhask.Province
import Daggerhask.Texture (Theme (..))
import Daggerhask.Route (Spot (..), route)
import Daggerhask.Sprites (Look (..), Material (..), SwingDir (..), Weapon (..), WeaponKind (..), monsters, weaponMake)
import Daggerhask.World

-- | Static levels, rebuilt from the seed rather than saved.
data World = World { wWilds, wCrypt, wIndoors :: Level, wSpec :: CryptSpec }

buildWorld :: Int -> World
buildWorld seed = worldWith (CryptSpec seed 0 Story Veldrane)

worldWith :: CryptSpec -> World
worldWith spec = World buildWilds (buildCrypt spec) buildIndoors spec

-- | The world with whichever crypt the game now needs. Call after 'step',
-- since taking a job opens a new one.
worldFor :: World -> Game -> World
worldFor w g
  | spec == wSpec w = w
  | otherwise = w { wCrypt = buildCrypt spec, wSpec = spec }
  where spec = cryptSpec g

level :: World -> Area -> Level
level w Wilds = wWilds w
level w Crypt = wCrypt w
level w Indoors = wIndoors w

-- | Body armour, from worst to best.
data Armour = Clothes | Leather | Chain | Plate
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | What the casting hand can do. The bolts are thrown, and True Sight lasts
-- until it is cast again. Recall sets a mark, and then goes back to it.
-- Blinking needs no hand; see 'blink'.
data Spell = Firebolt | Frostbind | TrueSight | Recall
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Player = Player
  { plX, plY, plZ, plYaw, plPitch, plVelY, plBob :: !Float
  , plHealth, plMaxHealth, plFatigue, plMaxFatigue, plMagicka, plMaxMagicka :: !Float
  , plGold, plPotions :: !Int
  , plWeapon :: !Weapon    -- ^ the one in hand
  , plPack :: [Weapon]     -- ^ weapons owned, oldest first; see 'carried'
  , plArmour :: !Armour
  , plSpell :: !Spell      -- ^ the one that casting uses
  , plSight :: !Bool       -- ^ whether True Sight is on
  , plBlade, plAthletics, plDestruction :: !Float  -- ^ skills, rising with use
  } deriving (Eq, Show, Read)

-- | Seconds left of drawing back for a blow, of recovering from one, of being
-- off balance after the player turned one aside, or of being held in ice.
data MobState = Calm | Hunting | Winding !Float | Striking !Float | Reeling !Float | Frozen !Float | Dead
  deriving (Eq, Show, Read)

data Mob = Mob
  { mbLook :: !Look, mbX, mbY, mbZ, mbHealth, mbAnim, mbYaw :: !Float
  , mbCharged :: !Bool     -- ^ whether an ironbound has drunk a spell since its last blow
  , mbPath :: [(Float, Float)]  -- ^ where to walk next to get round something in the way; see 'route'
  , mbState :: !MobState }
  deriving (Eq, Show, Read)

data Shot = Shot { shX, shY, shZ, shDX, shDY, shDZ, shLife :: !Float, shSpell :: !Spell, shMine :: !Bool }
  deriving (Eq, Show, Read)

data Item = Item { itLoot :: !Loot, itX, itY, itZ :: !Float } deriving (Eq, Show, Read)

-- | The player's guard. It can only catch a blow perfectly if it was raised
-- just before, and after being well rested; see 'guardAgainst'.
data Guard = Guard
  { gdUp :: Maybe Float   -- ^ seconds since it was raised, if it is up
  , gdRest :: !Float      -- ^ seconds it must still stay down to be well rested
  , gdJolt :: !Float      -- ^ from the last blow it met: 1 if held, 2 if perfectly timed, fading
  } deriving (Eq, Show, Read)

-- | How one swing leads to the next. A dragged swing that comes soon after
-- another, in a different direction, follows on from it and is quicker.
data Flow = Flow
  { flDir :: Maybe SwingDir   -- ^ direction of the latest swing, if it was dragged
  , flLeft :: !Float          -- ^ seconds left after it in which another can follow on
  , flQuick :: !Bool          -- ^ whether it followed on itself
  , flNext :: Maybe SwingDir  -- ^ lined up to start as soon as it ends
  } deriving (Eq, Show, Read)

noFlow :: Flow
noFlow = Flow Nothing 0 False Nothing

-- | Openness (0..1) and whether it is heading open.
data DoorState = DoorState !Float !Bool deriving (Eq, Show, Read)

data Screen = Title | Playing | Sheet | Inventory
  | Automap !Int  -- ^ of how many storeys above the player's
  | Travel !Int | Talk String String (Maybe Service) | Slain | Victory
  | Leaving  -- ^ asking whether to quit
  deriving (Eq, Show, Read)

-- | Where Recall goes back to, and what the place is called.
data Mark = Mark { mkArea :: !Area, mkX, mkY, mkZ, mkYaw :: !Float, mkName :: String }
  deriving (Eq, Show, Read)

data Quest = Unasked | Seeking | Recovered | Rewarded deriving (Eq, Ord, Show, Read)

-- | Paid and abandoned jobs stay on record, as closed, until the next begins.
data JobState = Underway | Fulfilled | Closed deriving (Eq, Show, Read)

data Job = Job
  { jbSeed, jbSite, jbTier, jbPay :: !Int  -- ^ deliveries have site -1, for none
  , jbHome :: !Int       -- ^ the settlement whose innkeeper gave it, and will pay
  , jbGoal :: !Goal
  , jbTarget :: String   -- ^ name of the monster, item or person
  , jbState :: !JobState
  } deriving (Eq, Show, Read)

data Game = Game
  { gSeed :: !Int
  , gArea :: !Area
  , gPlayer :: !Player
  , gMobs :: M.Map Area [Mob]
  , gItems :: M.Map Area [Item]
  , gDoors :: M.Map Int DoorState
  , gTraps :: M.Map Int Float          -- ^ seconds since each trap was set off, up to 'rearm'
  , gShots :: [Shot]
  , gSwing :: Maybe (SwingDir, Float)  -- ^ direction and seconds elapsed, which pass faster in a quick one
  , gFlow :: !Flow
  , gGuard :: !Guard
  , gCast :: Maybe Float               -- ^ seconds since a spell was cast, until the next can be
  , gLog :: [(Float, String)]          -- ^ seconds left on screen, message
  , gScreen :: Screen
  , gClock :: !Double                  -- ^ minutes since midnight on day one; see 'timeOfDay'
  , gHurt :: !Float                    -- ^ red flash, fading
  , gBlink :: !Float                   -- ^ seconds until the player can blink again
  , gMark :: Maybe Mark
  , gQuest :: Quest
  , gSeen :: S.Set (Int, Int, Int)     -- ^ explored crypt cells: x, z and storey
  , gJob :: Maybe Job
  , gJobsDone, gJobsOffered :: !Int
  , gTown :: !Int                      -- ^ the settlement whose people are about
  , gLayout :: !Int                    -- ^ see 'cryptLayout'
  , gRolls :: !Int                     -- ^ random numbers drawn so far
  } deriving (Eq, Show, Read)

data Input = Input
  { inForward, inStrafe :: !Float      -- ^ -1..1
  , inTurn, inLook :: !Float           -- ^ radians this step
  , inRun, inJump, inUse, inCast, inDrink :: !Bool
  , inSpell :: !Bool                   -- ^ change to the next spell
  , inBlink, inBlinkHeld :: !Bool      -- ^ just pressed, and still down
  , inSwing :: Maybe SwingDir
  , inAimed :: !Bool                   -- ^ whether that direction was dragged, not picked at random
  , inGuard :: !Bool                   -- ^ held, not just pressed
  , inSheet, inInventory, inMap, inBack :: !Bool
  , inChoice :: Maybe Int              -- ^ a number key: a menu option, or a weapon to ready
  , inTravel :: !Bool
  , inPick :: Maybe (Float, Float)     -- ^ a direction key just pressed, east and north, for the travel map
  }

noInput :: Input
noInput = Input 0 0 0 0 False False False False False False False False Nothing False False False False False False Nothing False Nothing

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

newGame :: World -> Int -> Game
newGame world seed = Game
  { gSeed = seed, gArea = Wilds
  , gPlayer = Player { plX = x, plY = y, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0, plBob = 0
                     , plHealth = 50, plMaxHealth = 50, plFatigue = 100, plMaxFatigue = 100, plMagicka = 40, plMaxMagicka = 40
                     , plGold = 20, plPotions = 1, plWeapon = IronSword, plPack = [IronSword], plArmour = Clothes, plSpell = Firebolt, plSight = False, plBlade = 32, plAthletics = 25, plDestruction = 28 }
  , gMobs = M.fromList [ (a, mobsIn (wSpec world) (level world a)) | a <- areas ]
  , gItems = M.fromList [ (a, itemsIn (level world a)) | a <- areas ]
  , gDoors = M.empty, gTraps = M.empty, gShots = [], gSwing = Nothing, gFlow = noFlow, gGuard = Guard Nothing 0 0
  , gCast = Nothing, gLog = [], gScreen = Title, gClock = 9 * 60, gHurt = 0, gBlink = 0, gMark = Nothing, gQuest = Unasked, gSeen = S.empty
  , gJob = Nothing, gJobsDone = 0, gJobsOffered = 0, gTown = 0, gLayout = cryptLayout, gRolls = 0
  }
  where
    ((x, y, z), yaw) = lvStart (wWilds world)
    areas = [minBound .. maxBound]

-- | A level's creatures and loot as they are before anyone disturbs them.
mobsIn :: CryptSpec -> Level -> [Mob]
mobsIn (CryptSpec _ tier goal _) lv =
  [ Mob l x y z (health i l) (hash 3 i 0) 0 False [] Calm | (i, (l, (x, y, z))) <- zip [0 ..] (lvSpawns lv) ]
  where
    health i l | Slay _ <- goal, i == 0 = 40 + 14 * fromIntegral tier
               | hostile l && lvArea lv == Crypt = maxHealthOf l * (1 + 0.12 * fromIntegral tier)
               | otherwise = maxHealthOf l

itemsIn :: Level -> [Item]
itemsIn lv = [ Item l x y z | (l, (x, y, z)) <- lvLoot lv ]

-- | Changes whenever the same seed starts to give a different crypt, which is
-- when what a saved game says about its crypt no longer fits.
cryptLayout :: Int
cryptLayout = 4

-- | Put the crypt of a game saved with another layout back as it was before
-- anyone went in, except that whatever the player went there for stays done.
-- Whoever is inside finds themselves at the way out.
relaid :: Game -> Game
relaid g
  | gLayout g == cryptLayout = g
  | gArea g == Crypt = say "The passages are not as you remember them." (onPlayer atGate g') { gShots = [] }
  | otherwise = g'
  where
    spec = cryptSpec g
    crypt = buildCrypt spec
    met = maybe (gQuest g `elem` [Recovered, Rewarded]) ((/= Underway) . jbState) (gJob g)
    fallen ms = case ms of m : rest | met, hostile (mbLook m) -> m { mbHealth = 0, mbState = Dead } : rest; _ -> ms
    ((x, y, z), yaw) = lvStart crypt
    atGate p = p { plX = x, plY = y, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0 }
    g' = g { gMobs = M.insert Crypt (fallen (mobsIn spec crypt)) (gMobs g)
           , gItems = M.insert Crypt [ i | i <- itemsIn crypt, not (met && itLoot i == LootRelic) ] (gItems g)
           , gDoors = M.empty, gTraps = M.empty, gSeen = S.empty, gLayout = cryptLayout
           , gMark = if fmap mkArea (gMark g) == Just Crypt then Nothing else gMark g }

-- | Parse a saved game, filling in fields that older versions did not have.
readSave :: String -> Maybe Game
readSave s0 = relaid . (if flat then grounded else id) <$> readMaybe (foldl upgrade (unready (if single then unseen s0 else s0))
  [ ("gCast = ", "Nothing, ", "gLog = ")
  , ("gGuard = ", "Guard {gdUp = Nothing, gdRest = 0.0, gdJolt = 0.0}, ", "gCast = ")
  , ("gFlow = ", "Flow {flDir = Nothing, flLeft = 0.0, flQuick = False, flNext = Nothing}, ", "gGuard = ")
  , ("plWeapon = ", "IronSword, plArmour = Clothes, ", "plBlade = ")
  , ("plPack = ", "[IronSword], ", "plArmour = ")  -- everyone set out with one
  , ("plSpell = ", "Firebolt, ", "plBlade = ")
  , ("plSight = ", "False, ", "plBlade = ")
  , ("shSpell = ", "Firebolt, ", "shMine = ")
  , ("gBlink = ", "0.0, ", "gQuest = ")
  , ("gMark = ", "Nothing, ", "gQuest = ")
  , ("mbCharged = ", "False, ", "mbState = ")
  , ("mbPath = ", "[], ", "mbState = ")
  , ("mbY = ", "0.0, ", "mbZ = ")
  , ("itY = ", "0.0, ", "itZ = ")
  , ("gTraps = ", "fromList [], ", "gShots = ")
  , ("gJob = ", "Nothing, gJobsDone = 0, gJobsOffered = 0, ", "gRolls = ")
  , ("gTown = ", "0, ", "gRolls = ")
  , ("gLayout = ", "0, ", "gRolls = ")
  , ("jbHome = ", "0, ", "jbGoal = ") ])  -- there was only Harrowmere
  where
    -- Creatures and loot once had no height of their own, and there was only
    -- one floor for them to be on.
    flat = not (any (`isInfixOf` s0) ["mbY = ", "itY = "])
    grounded g = g { gMobs = M.mapWithKey (\a -> map (\m -> m { mbY = ground a (mbX m) (mbZ m) })) (gMobs g)
                   , gItems = M.mapWithKey (\a -> map (\i -> i { itY = ground a (itX i) (itZ i) })) (gItems g) }
      where ground = groundOf . level (worldWith (cryptSpec g))
    -- Crypts once had a single storey, which seen cells did not mention.
    single = not ("gLayout = " `isInfixOf` s0)
    unseen s | seen `isPrefixOf` s = seen ++ "fromList []" ++ drop 1 (dropWhile (/= ']') s)
    unseen (c : t) = c : unseen t
    unseen [] = []
    seen = "gSeen = "
    -- Blink was once a spell to be readied like the others.
    unready s | blinking `isPrefixOf` s = "plSpell = Firebolt" ++ drop (length blinking) s
    unready (c : t) = c : unready t
    unready [] = []
    blinking = "plSpell = Blink"
    -- If a field is missing, put it and its value in front of the next field,
    -- everywhere that one appears.
    upgrade s (field, value, next)
      | field `isInfixOf` s = s
      | otherwise = insert s
      where
        insert t | next `isPrefixOf` t = field ++ value ++ next ++ insert (drop (length next) t)
        insert (c : t) = c : insert t
        insert [] = []

-- Queries --------------------------------------------------------------------

charLevel :: Player -> Int
charLevel p = 1 + max 0 (floor ((plBlade p + plAthletics p + plDestruction p - 85) / 10))

isNight :: Game -> Bool
isNight = nightAt . gClock

nightAt :: Double -> Bool
nightAt t = h < 5.5 || h > 20 where h = snd (timeOfDay t) / 60

eyeHeight :: Float
eyeHeight = 1.65

doorOpenness :: Game -> Int -> Float
doorOpenness g i = case M.lookup i (gDoors g) of Just (DoorState o _) -> o; Nothing -> 0

-- | Does the player know of this door? A secret one has to have been opened, or
-- be seen with True Sight.
known :: Game -> Int -> Door -> Bool
known g i d = case dMake d of Secret _ _ -> M.member i (gDoors g) || plSight (gPlayer g); _ -> True

-- | Is this cell on the player's map? What lies behind a secret door stays off
-- it until the door is found.
charted :: Level -> Game -> (Int, Int, Int) -> Bool
charted lv g c = gArea g /= Crypt || S.member c (gSeen g) && maybe True (\i -> maybe True (known g i) (lvDoors lv V.!? i)) (lvHidden lv c)

-- | Is a point inside a wall, building or closed door?
blockedAt :: World -> Game -> Float -> Float -> Float -> Bool
blockedAt = blockedBy (const True)

-- | The same for sight and bolts, which go through bars and over water.
opaqueAt :: World -> Game -> Float -> Float -> Float -> Bool
opaqueAt = blockedBy (not . barred)

-- | Is this something that only a lever opens?
barred :: Door -> Bool
barred d = case dMake d of Portcullis -> True; Flood _ -> True; _ -> False

-- | How deep the water is over the ground at a place in a crypt.
waterOver :: World -> Game -> Place -> Float
waterOver world g q@(x, y, z) = case if gArea g == Crypt then lvWater lv q else Nothing of
  Just (top, drain) -> max 0 (top - maybe 0 ((* floodDepth) . doorOpenness g) drain - lvFloor lv x y z)
  Nothing -> 0
  where lv = wCrypt world

-- | What is left of someone's speed at a place, if their feet are in water.
wading :: World -> Game -> Place -> Float
wading world g q@(x, y, z)
  | depth <= 0 || y - lvFloor (wCrypt world) x y z > depth = 1
  | otherwise = 1 - 0.45 * min 1 (depth / 0.4)
  where depth = waterOver world g q

blockedBy :: (Door -> Bool) -> World -> Game -> Float -> Float -> Float -> Bool
blockedBy counts world g x y z = lvSolid lv x y z || (gArea g == Crypt && V.any id (V.imap shut (lvDoors lv)))
  where
    lv = level world (gArea g)
    -- Someone about to step up into a doorway is still a little below it.
    shut i d = y >= dY d - climb && y <= dY d + dHeight d && abs (across d) < thick d && abs (along d) <= dHalf d && doorOpenness g i < 0.6 && counts d
    thick d = case dMake d of Flood _ -> dHalf d; _ -> 0.2
    across d = if dSpansX d then z - dZ d else x - dX d
    along d = if dSpansX d then x - dX d else z - dZ d

-- | Points all over the square that a body of some radius takes up.
underBody :: Float -> Float -> Float -> [(Float, Float)]
underBody r x z = [ (x + i, z + j) | i <- [-r, 0, r], j <- [-r, 0, r] ]

-- | The ground under a body of some radius that comes to a place, if it fits
-- there: how low it is, where the body would stand and how high it is. There
-- must be nothing solid in the way or hanging too low, no step higher than
-- 'climb', and no drop deeper than some limit, on the way or once there.
underfoot :: World -> Game -> Float -> Float -> Place -> Maybe (Float, Float, Float)
underfoot world g r deepest (x, y, z) = case mapM under (underBody r x z) of
  Just fs | least >= stand - deepest -> Just (least, stand, most)
    where least = minimum fs; most = maximum fs
          stand = if gArea g == Wilds then lvFloor lv x y z else most  -- see 'footing'
  _ -> Nothing
  where
    lv = level world (gArea g)
    under (a, b)
      | f > y + climb || f < y - deepest || blockedAt world g a h b || lvCeil lv a h b < h + headroom = Nothing
      | otherwise = Just f
      where f = lvFloor lv a y b; h = max f y

-- | Slide a body of some radius along walls and around obstacles. It may climb
-- at most 'climb', and go over ledges no deeper than some limit.
slide :: World -> Game -> Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> (Float, Float)
slide world g r deepest y (x, z) (dx, dz)
  | not (touching (x', z')) = (x', z')
  | free px pz && not (touching (px, pz)) = (px, pz)
  | touching (x, z) = (x', z')  -- already inside one, so let it walk out
  | otherwise = (x, z)
  where
    lv = level world (gArea g)
    x' = if free (x + dx) z then x + dx else x
    z' = if free x' (z + dz) then z + dz else z
    free a b = underfoot world g r deepest (a, y, b) /= Nothing && (lvDeep lv x z || not (or [ lvDeep lv p q | (p, q) <- underBody r a b ]))
    touching (a, b) = or [ apart o a b < obRadius o + r - 0.001 | o <- lvObstacles lv a b ]
    apart o a b = sqrt ((a - obX o) ^ (2 :: Int) + (b - obZ o) ^ (2 :: Int))
    -- Pushing straight out of a round obstacle carries the body around it.
    (px, pz) = foldl push (x', z') (lvObstacles lv x' z')
    push (a, b) o
      | d >= reach = (a, b)
      | d < 0.001 = (obX o + reach, b)
      | otherwise = (obX o + (a - obX o) * reach / d, obZ o + (b - obZ o) * reach / d)
      where d = apart o a b; reach = obRadius o + r

-- | As far as a body may fall off a ledge: creatures go only where they could
-- climb back, but the player anywhere.
warily, freely :: Float
warily = climb
freely = 1 / 0

-- | Would a bolt stop at this point, leaving creatures aside?
stopsBolt :: World -> Game -> Float -> Float -> Float -> Bool
stopsBolt world g x y z = opaqueAt world g x y z || y < lvFloor lv x (y - climb) z || y > lvCeil lv x (y - climb) z || or
  [ y < obTop o && (x - obX o) ^ (2 :: Int) + (z - obZ o) ^ (2 :: Int) < obRadius o * obRadius o | o <- lvObstacles lv x z ]
  where lv = level world (gArea g)

-- | Is there nothing solid between two points? Whether people can see each
-- other goes by their heads; see 'headAt'.
sightline :: World -> Game -> Place -> Place -> Bool
sightline world g (x0, y0, z0) (x1, y1, z1) = not (any blocked [1 .. n - 1])
  where
    n = max 1 (ceiling (sqrt ((x1 - x0) ^ (2 :: Int) + (y1 - y0) ^ (2 :: Int) + (z1 - z0) ^ (2 :: Int)) / 0.3)) :: Int
    blocked i = let t = fromIntegral i / fromIntegral n in opaqueAt world g (x0 + (x1 - x0) * t) (y0 + (y1 - y0) * t) (z0 + (z1 - z0) * t)

maxHealthOf, damageOf, speedOf, armourOf :: Look -> Float
maxHealthOf l = case l of LRat -> 9; LSkeleton -> 24; LGhoul -> 34; LLich -> 80; LWolf -> 16; LWraith -> 26; LMimic -> 24; LCaller -> 30; LIronbound -> 45; _ -> 1000
damageOf l = case l of LRat -> 4; LSkeleton -> 8; LGhoul -> 10; LLich -> 12; LWolf -> 6; LWraith -> 5; LMimic -> 11; LCaller -> 6; LIronbound -> 12; _ -> 0
speedOf l = case l of LRat -> 3.4; LSkeleton -> 2.7; LGhoul -> 1.9; LLich -> 1.8; LWolf -> 5; LWraith -> 2.3; LMimic -> 2.4; LCaller -> 2; LIronbound -> 1.7; _ -> 0.9
armourOf l = case l of LRat -> 5; LSkeleton -> 15; LGhoul -> 5; LLich -> 25; LWolf -> 8; LWraith -> 10; LMimic -> 12; LCaller -> 5; LIronbound -> 20; _ -> 0

-- | How tall a creature stands, for bolts to hit.
bodyHeight :: Mob -> Float
bodyHeight m = case mbLook m of
  LRat -> 1.1
  LWolf -> 1.1
  LMimic -> if mbState m == Calm then 0.6 else 1.2
  _ -> 2.1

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

hostile :: Look -> Bool
hostile l = l `elem` monsters

nameOf :: Look -> String
nameOf l = case l of
  LRat -> "giant rat"; LSkeleton -> "skeletal warrior"; LGhoul -> "ghoul"; LLich -> "Veldrane the Unburied"
  LWolf -> "wolf"; LWraith -> "wraith"; LMimic -> "mimic"; LCaller -> "gravecaller"; LIronbound -> "ironbound"
  LElder -> "Elder Maerwyn"
  LVillager n -> ["Tobin", "Ysolde", "Garrick", "Linnet", "Corwin", "Hesper"] !! (n `mod` 6)
  LPatron n -> ["Hob", "Agnes", "Diccon", "Marjory", "Rafe", "Edith"] !! (n `mod` 6)
  LInnkeeper -> "Innkeeper"; LMerchant -> "Shopkeeper"; LAcolyte -> "Acolyte"

-- Helpers --------------------------------------------------------------------

-- | Next pseudo-random number in [0,1).
roll :: Game -> (Float, Game)
roll g = (hash (gSeed g + 977) (gRolls g) 5, g { gRolls = gRolls g + 1 })

-- | A noun with "a" or "an" before it.
withArticle :: String -> String
withArticle s = (if take 1 s `elem` map pure "aeiou" then "an " else "a ") ++ s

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

playerAt :: Player -> Place
playerAt p = (plX p, plY p, plZ p)

mobAt :: Mob -> Place
mobAt m = (mbX m, mbY m, mbZ m)

-- | Where the head is of someone standing at a place, near enough.
headAt :: Place -> Place
headAt (x, y, z) = (x, y + 1.4, z)

-- | How far apart two places are. Differences in height count only between
-- storeys, so that steps and slopes shorten nobody's reach.
between :: Place -> Place -> Float
between (x, y, z) (x', y', z') = sqrt ((x - x') ^ (2 :: Int) + (z - z') ^ (2 :: Int) + (if storeysApart y y' then (y - y') ^ (2 :: Int) else 0))

distTo :: Player -> Place -> Float
distTo = between . playerAt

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
  Leaving | inBack inp -> g { gScreen = Playing }
          | otherwise -> g
  Sheet | inSheet inp || inBack inp -> g { gScreen = Playing }
        | otherwise -> g
  Inventory | inInventory inp || inBack inp -> g { gScreen = Playing }
            | Just n <- inChoice inp -> ready n g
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
  , gCast = case gCast g of Just t | t + dt < castCooldown -> Just (t + dt); _ -> Nothing
  , gLog = [ (t - dt, s) | (t, s) <- gLog g, t > dt ] }
  where
    rest p = p { plMagicka = min (magickaCap p) (plMagicka p + dt * magickaRate p) }
    -- A trickle in a fight; from empty to full in ten seconds otherwise.
    magickaRate p = if inDanger world g then 0.5 else plMaxMagicka p / 10

-- | Is anything after the player? Monsters that have not noticed them do not
-- count, nor do distant pursuers that have lost sight of them.
inDanger :: World -> Game -> Bool
inDanger world g = any (not . shMine) (gShots g) || any threat (mobsHere g)
  where
    p = gPlayer g
    -- Something on another storey is no danger until it comes into sight.
    threat m = hostile (mbLook m) && mbState m `notElem` [Calm, Dead] && (d < 12 && not (storeysApart (mbY m) (plY p)) || d < 26 && seen)
      where
        d = distTo p (mobAt m)
        seen = sightline world g (headAt (mobAt m)) (headAt (playerAt p))

-- | The height anyone would stand at, coming to a point at some height.
-- Furniture and ledges bear anyone with so much as a foot on them. They would
-- sink in beside them otherwise, and be held fast.
footing :: World -> Game -> Float -> Float -> Float -> Float
footing world g y x z
  | gArea g /= Wilds = maximum (lvFloor lv x y z : [ h | (a, b) <- underBody 0.35 x z, not (lvSolid lv a (y + 1) b), let h = lvFloor lv a y b, h <= y + climb ])
  | otherwise = lvFloor lv x y z
  where lv = level world (gArea g)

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
    landed | plVelY p < 0 && vel' == 0, hurt > 0 = say "You land hard." . harm hurt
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

-- | Set off the traps that the player treads on, and see to those that were set
-- off before. A step onto a plate gives a moment to get clear of it. A trap is
-- ready again some time after, once nobody is standing on it. Monsters know
-- where to put their feet, but spikes make no exception for them.
springTraps :: World -> Float -> Game -> Game -> Game
springTraps world dt before after
  | gArea after /= Crypt = after
  | otherwise = V.ifoldl' go after (lvTraps (wCrypt world))
  where
    go g i t = case M.lookup i (gTraps g) of
      Just s | s < rearm ->
        let s' = s + dt; due at = s < at && s' >= at
        in (case tpMake t of
              Spikes | due 0.4 -> foldr (stabMob t) (if over t g then stab g else g) [0 .. length (mobsHere g) - 1]
                     | s >= 0.4 && s < 1.5 && over t g && not (over t before) -> stab g
              Spitter x y z _ | due 0.3 -> spit t (x, y, z) g
              _ -> g)
           `then'` M.insert i (if s' >= rearm && treading t g then rearm - 0.01 else min rearm s')
      _ | treading t g -> say "Something clicks underfoot." g `then'` M.insert i 0
        | otherwise -> g
    then' g f = g { gTraps = f (gTraps g) }
    on r h t (x, y, z) = abs (x - tpX t) < r && abs (z - tpZ t) < r && y > tpY t - 0.5 && y < tpY t + h
    treading t = on 0.65 0.12 t . playerAt . gPlayer
    over t = on 0.85 0.5 t . playerAt . gPlayer
    stab g = let (n, g') = roll g in say "Spikes shoot up from the floor!" (hurtPlayer ((8 + 8 * n) * menace g) g')
    stabMob t i g = case drop i (mobsHere g) of
      m : _ | hostile (mbLook m), mbState m /= Dead, on 0.85 0.5 t (mobAt m) -> damageMob i (12 * menace g) g
      _ -> g
    -- At chest height over the plate, wherever the player has got to.
    spit t (x, y, z) g = let (dx, dy, dz) = (tpX t - x, tpY t + 1.2 - y, tpZ t - z); k = 9 / sqrt (dx * dx + dy * dy + dz * dz)
                         in g { gShots = Shot x y z (dx * k) (dy * k) (dz * k) shotLife Firebolt False : gShots g }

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

-- Interaction ----------------------------------------------------------------

data Target = AtDoor Int | AtLever Lever | AtPortal Portal | AtMob Mob

-- | The nearest usable thing in front of the player.
focus :: World -> Game -> Maybe Target
focus world g
  | null near = Nothing
  | otherwise = Just (snd (minimumBy (comparing fst) near))
  where
    p = gPlayer g
    lv = level world (gArea g)
    near = [ (d, t) | (at@(x, _, z), reach, t) <- things, let d = distTo p at, d < reach, angleOff p x z < 0.7 || d < 0.6 ]
    -- A door cannot shut on the player, so standing in one must not hide the next.
    things = [ ((dX d, dY d, dZ d), 2.8, AtDoor i) | gArea g == Crypt, (i, d) <- zip [0 ..] (V.toList (lvDoors lv)), if barred d then M.notMember i (gDoors g) else not (inDoorway d (playerAt p)) ]
          -- Levers stay down.
          ++ [ ((leX l, leY l, leZ l), 2.6, AtLever l) | l <- lvLevers lv, M.notMember (leDoor l) (gDoors g) ]
          ++ [ ((ptX q, ptY q, ptZ q), 3, AtPortal q) | q <- lvPortalsNear lv (plX p) (plZ p) ]
          ++ [ (mobAt m, 3, AtMob m) | m <- mobsHere g, not (hostile (mbLook m)) ]

-- | Is someone standing in a doorway?
inDoorway :: Door -> Place -> Bool
inDoorway d (x, y, z) = abs (x - dX d) < 0.9 && abs (z - dZ d) < 0.9 && not (storeysApart y (dY d))

focusName :: World -> Game -> Maybe String
focusName world g = case focus world g of
  Just (AtPortal q) -> Just (ptName q)
  Just (AtMob m) | Just j <- gJob g, gArea g == Crypt -> Just (jbTarget j)
                 | otherwise -> Just (nameOf (mbLook m))
  Just (AtDoor i) | Just d <- lvDoors (level world (gArea g)) V.!? i, known g i d -> Just (case dMake d of Hinged -> "Door"; Portcullis -> "Portcullis"; Flood _ -> "Deep water"; Secret _ _ -> "Secret door")
                  | otherwise -> Nothing
  Just (AtLever _) -> Just "Lever"
  Nothing -> Nothing

useThing :: World -> Input -> Game -> Game
useThing world inp g
  | not (inUse inp) = g
  | otherwise = case focus world g of
      Nothing -> g
      Just (AtDoor i) | Portcullis <- dMake (doors V.! i) -> say "It is far too heavy to lift. Something else must raise it." g
                      | Flood _ <- dMake (doors V.! i) -> say "It is too deep to cross. There must be a way to drain it." g
      Just (AtDoor i) -> case M.lookup i (gDoors g) of
        Just (DoorState o True) | not (occupied i) -> g { gDoors = M.insert i (DoorState o False) (gDoors g) }
        Just (DoorState _ True) -> say "Something blocks the door." g
        Just (DoorState o False) -> g { gDoors = M.insert i (DoorState o True) (gDoors g) }
        Nothing -> (case dMake (doors V.! i) of Secret _ _ -> say "Part of the wall swings back!"; _ -> id) (open i)
      Just (AtLever l) -> say ((case dMake (doors V.! leDoor l) of Flood _ -> "Water drains away "; _ -> "Bars grind open ") ++ bearing (doors V.! leDoor l) ++ ".") (open (leDoor l))
      Just (AtMob m) | Just j <- gJob g, gArea g == Crypt -> meetCaptive j g
                     | otherwise -> talkTo (mbLook m) g
      Just (AtPortal q) -> enter q
  where
    doors = lvDoors (level world (gArea g))
    open i = g { gDoors = M.insert i (DoorState 0 True) (gDoors g) }
    bearing d = bearingName (dX d - plX p) (dZ d - plZ p) ++ (if not (storeysApart (dY d) (plY p)) then "" else if dY d < plY p then ", further down" else ", higher up")
      where p = gPlayer g
    occupied i = any (inDoorway (doors V.! i)) (playerAt (gPlayer g) : [ mobAt m | m <- mobsHere g, mbState m /= Dead ])
    enter q = case ptService q of
      EnterCrypt i | i == openSite g -> say (airOf (csTheme (wSpec world))) (travel Crypt (lvStart (wCrypt world)))
                   | otherwise -> say "The way is barred. You have no business here." g
      LeaveCrypt -> say "You step out into the open air." (travel Wilds (outside (wWilds world)))
      LeaveHouse | Just r <- roomAt (plX (gPlayer g)) (plZ (gPlayer g)) -> travel Wilds (onto (wWilds world) (rmOutside r))
                 | otherwise -> g
      s | s `elem` [Tavern, Store, Temple], Just r <- roomBehind (ptX q) (ptZ q) -> peopled (travel Indoors (onto (wIndoors world) (rmInside r)))
      House | isNight g -> say "The door is barred for the night." g
            | otherwise -> say "The door is locked. Nobody answers." g
      Signpost i -> g { gScreen = Talk (ptName q) (signText (signs !! i)) Nothing }
      s -> serve (ptName q) s g
    outside lv = case [ q | q <- lvPortals lv, ptService q == EnterCrypt (openSite g) ] of
      (q : _) -> onto lv (ptX q, ptZ q - 1.6, pi)
      [] -> lvStart lv
    onto lv (x, z, yaw) = ((x, groundOf lv x z, z), yaw)
    travel a ((x, y, z), yaw) = onPlayer (\p -> p { plX = x, plZ = z, plY = y, plYaw = yaw, plPitch = 0, plVelY = 0 })
                             g { gArea = a, gShots = [], gSwing = Nothing, gCast = Nothing }

-- | Fill the room the player is in with whoever is there at this hour.
peopled :: Game -> Game
peopled g = case roomAt (plX (gPlayer g)) (plZ (gPlayer g)) of
  Just r | gArea g == Indoors -> setMobs [ Mob l x (rmFloor r x z) z (maxHealthOf l) 0 0 False [] Calm | (l, x, z) <- rmFolk r (gClock g) ] g
  _ -> g

-- | Open a service's menu.
serve :: String -> Service -> Game -> Game
serve who s g = g { gScreen = Talk who (greeting s) (Just s) }

signText :: Sign -> String
signText s = unlines [ tnName t ++ ", " ++ km (sqrt ((tnX t - sgX s) ^ (2 :: Int) + (tnZ t - sgZ s) ^ (2 :: Int))) ++ " " ++ bearingName (tnX t - sgX s) (tnZ t - sgZ s) | t <- map townAt (sgLeads s) ]
  where km d = let n = round (d / 100) :: Int in show (n `div` 10) ++ "." ++ show (n `mod` 10) ++ " km"

greeting :: Service -> String
greeting s = case s of
  Tavern -> "A low fire, a sour smell of ale. \"Bed's clean enough. Mostly.\""
  Store -> "Blades on the wall, mail on a stand, stoppered glass on the shelves. \"Going up to the crypt? Not dressed like that.\""
  Temple -> "The acolyte looks over your wounds. \"Sit where the flame can see you. The chapel asks a little for its upkeep.\""
  WeaponRack -> "Oiled and hung with care, each with its price on a tag."
  _ -> ""

-- | Numbered options offered by a service.
choices :: Service -> Game -> [(String, World -> Game -> Game)]
choices s g = case s of
  Tavern -> [ ("Rest until morning (8 gold)", \_ -> pay 8 (sleepTill 7 "You wake at first light, rested."))
            , ("Rest until night (8 gold)", \_ -> pay 8 (sleepTill 21 "You wake after dark, rested."))
            , work, leave ]
  JobOffer -> [("Take the job", const takeJob), ("Hear about another", const (showOffer . passOver)), ("Not today", const id)]
  JobTerms -> [("Get back to it", const id), ("Give up the job", const (say "You give up the job." . closeJob))]
  Store -> [("Healing potion (15 gold)", \_ -> pay 15 (say "You pocket the potion." . onPlayer (\p -> p { plPotions = plPotions p + 1 })))]
    ++ [ ("Look at the weapons", \_ h -> h { gScreen = Talk shop "\"Swords for flesh, maces for bone. A dagger's quick, and finds the soft parts.\"" (Just WeaponRack) }) | not (null forSale) ]
    ++ [ (armourName a ++ ", blocks " ++ percent (1 - armourLets a) ++ " (" ++ show (armourPrice a) ++ " gold)"
         , \_ -> pay (armourPrice a) (say ("You put on the " ++ map toLower (armourName a) ++ ".") . onPlayer (\p -> p { plArmour = a })))
       | a <- [minBound .. maxBound], a > plArmour p0 ]
    ++ [leave]
  MarkMenu -> [ ("Return to " ++ lowerThe (mkName k), \w -> recall w k) | Just k <- [gMark g] ] ++ [("Move your mark here", const (setMark . spend Recall)), ("Let it be", const id)]
  -- The player always has a weapon, so this never outgrows the number keys.
  WeaponRack -> [ (weaponName w ++ ", " ++ weaponStats w ++ " (" ++ show (weaponPrice w) ++ " gold)"
                  , \_ -> pay (weaponPrice w) (say ("You buckle on the " ++ map toLower (weaponName w) ++ ".") . wield w))
                | w <- forSale ] ++ [leave]
  Temple -> [("Be healed (" ++ show healCost ++ " gold)", \_ -> pay healCost (say "Warmth spreads through you." . onPlayer (\p -> p { plHealth = plMaxHealth p }))), leave]
  _ -> [leave]
  where
    leave = ("Leave", const id)
    work = case gJob g of
      Just j | jbState j == Fulfilled -> if tnId (here g) == jbHome j then ("Collect your pay (" ++ show (jbPay j) ++ " gold)", const (getPaid j))
                 else ("Talk about the job", const (innkeeper ("\"That's between you and " ++ lowerThe (tnTavern (townAt (jbHome j))) ++ ", in " ++ tnName (townAt (jbHome j)) ++ ". They'll have your pay.\"") Nothing))
             | jbState j == Underway, jbGoal j == Deliver (tnId (here g)) -> ("Hand over " ++ jbTarget j ++ " (" ++ show (jbPay j) ++ " gold)", const (getPaid j))
             | jbState j == Underway -> ("Talk about the job", const (innkeeper (jobPitch j) (Just JobTerms)))
      _ | gQuest g == Rewarded -> ("Ask about work", const showOffer)
        | tnId (here g) /= 0 -> ("Ask about work", const (innkeeper "\"Not for a stranger. The elder at Harrowmere wants someone with a sword. Do right by her, and folk here will hear of it.\"" Nothing))
        | otherwise -> ("Ask about work", const (innkeeper "\"There'll be work once folk stop fearing the road. See the elder first, out at the crossroads. She's looking for someone with a sword.\"" Nothing))
    shop = case gScreen g of Talk who _ _ -> who; _ -> ""
    -- Nothing worse than what the player has of the same kind.
    forSale = [ w | w <- [minBound .. maxBound], let (kind, material) = weaponMake w
                  , null [ () | o <- carried p0, let (k, m) = weaponMake o, k == kind, m >= material ] ]
    percent x = show (round (x * 100) :: Int) ++ "%"
    p0 = gPlayer g
    healCost = ceiling ((plMaxHealth p0 - plHealth p0) / 5) :: Int
    pay n act h
      | plGold (gPlayer h) >= n = act (onPlayer (\p -> p { plGold = plGold p - n }) h)
      | otherwise = say "You cannot afford that." h
    sleepTill hour s h = say s (peopled (onPlayer refresh h { gClock = nextTime (hour * 60) (gClock h) }))
    refresh p = p { plHealth = plMaxHealth p, plFatigue = plMaxFatigue p, plMagicka = magickaCap p }
    nextTime m t = fromIntegral (floor ((t - m) / 1440) + 1 :: Int) * 1440 + m

talkTo :: Look -> Game -> Game
talkTo LElder g = case gQuest g of
  Unasked -> talk "\"You carry a sword, so perhaps you'll listen. Veldrane lies in the crypt north of here, and he does not lie still. He has taken the Ashen Chalice from our chapel. Bring it back to me, and what gold the village has is yours.\"" g { gQuest = Seeking }
  Seeking -> talk "\"The road north leads straight to the crypt. He will be in the deepest chamber, furthest from the light.\"" g
  Recovered -> say "You receive 200 gold." (onPlayer (\p -> p { plGold = plGold p + 200 }) g { gQuest = Rewarded, gScreen = Victory })
  Rewarded -> talk "\"Harrowmere sleeps soundly, thanks to you. If you want more work, ask at the Drowned Lantern.\"" g
  where talk s h = h { gScreen = Talk (nameOf LElder) s Nothing }
talkTo LInnkeeper g = serve (tnTavern (here g)) Tavern g
talkTo LMerchant g = serve (tnStore (here g)) Store g
talkTo LAcolyte g = serve (tnTemple (here g)) Temple g
talkTo l g = g' { gScreen = Talk (nameOf l) (rumours !! min (length rumours - 1) (floor (r * fromIntegral (length rumours)))) Nothing }
  where
    (r, g') = roll g
    rumours | LPatron _ <- l = overAle
            | tnId (here g) == 0 = ofHarrowmere
            | otherwise = ofElsewhere (here g)
    overAle =
      [ "\"Pull up a stool. Mind that one, it's got a short leg.\""
      , "\"I'd go down a crypt myself, if it weren't for my knees.\""
      , "\"It fills up in here after dark. Nobody likes the walk home.\""
      , "\"The beds are clean. It's the snoring through the wall you pay for.\"" ]
      ++ [ "\"I walked here from " ++ tnName o ++ ". Never again without a dagger. Wolves.\"" | o <- neighbours (here g) ]
      ++ common
    ofElsewhere t =
      [ "\"You've found " ++ tnName t ++ ". Not much of a " ++ kindName (tnKind t) ++ ", but it's ours.\""
      , "\"There's beds at " ++ lowerThe (tnTavern t) ++ ", if you've eight gold.\"" ]
      ++ [ "\"Keep clear of " ++ lowerThe (stName s) ++ ", out " ++ stWhere s ++ ". Nobody goes there now.\"" | s <- sites, stTown s == tnId t ]
      ++ [ "\"Follow the road " ++ bearingName (tnX o - tnX t) (tnZ o - tnZ t) ++ " and you'll come to " ++ tnName o ++ ".\"" | o <- neighbours t ]
      ++ common
    ofHarrowmere =
      [ "\"The Drowned Lantern has beds, west side of the crossroads. Don't ask how it got the name.\""
      , "\"Oswin sells steel and mail across from the tavern. There's silver too, if you've the coin.\""
      , "\"Lights up at the crypt again last night. The elder is beside herself.\""
      , "\"The chapel will close your wounds, for a coin or two.\"" ] ++ common
    common =
      [ "\"A blade just skids off a skeleton. Take a mace to it, and hear it crack.\""
      , "\"A downward chop hits hardest, but it's the easiest to dodge.\""
      , "\"Wolves come down from the hills after dark. You'll hear them before you see them.\""
      , "\"Steel goes through a wraith like smoke. Fire doesn't, nor silver.\""
      , "\"There's armour walks some crypts with nobody in it. It drinks spells. Turn its blow aside and the visor drops, and then you can burn it.\""
      , "\"If a heap of gold winks at you, hit it.\"" ]

-- | What to call the place the player is in.
placeName :: Game -> String
placeName g = case gArea g of
  Crypt -> cryptName g
  Indoors -> maybe (whereabouts g) rmName (roomAt (plX (gPlayer g)) (plZ (gPlayer g)))
  Wilds -> whereabouts g

-- | What to call the part of the surface the player is in.
whereabouts :: Game -> String
whereabouts g
  | d < townRadius (tnKind t) + 40 = tnName t
  | otherwise = "The wilds near " ++ tnName t
  where (t, d) = townNear (plX (gPlayer g)) (plZ (gPlayer g))

-- | Settlements that a road leads to.
neighbours :: Town -> [Town]
neighbours t = [ townAt (if rdFrom r == tnId t then rdTo r else rdFrom r) | r <- roads, tnId t `elem` [rdFrom r, rdTo r] ]

-- Travel ---------------------------------------------------------------------

-- | Somewhere on the travel map, and where a traveller arrives.
data Dest = Dest { dsName, dsKind :: String, dsX, dsZ :: !Float, dsArrive :: !(Float, Float, Float) }

-- | Every settlement by its index, then the crypt the player has business in.
destinations :: Game -> [Dest]
destinations g = [ Dest (tnName t) (kindName (tnKind t)) (tnX t) (tnZ t) (arrival t) | t <- towns ]
  ++ [ Dest (stName s) "crypt" (stX s) (stZ s) (stX s, stZ s - 7, 0) | errand, let s = siteAt (openSite g) ]
  where errand = maybe (gQuest g == Seeking) (\j -> jbState j == Underway && jbSite j >= 0) (gJob g)

-- | Open the travel map at the place the player most likely wants.
unfold :: Game -> Game
unfold g
  | gArea g /= Wilds = say "You must be outdoors to set out." g { gScreen = Playing }
  | otherwise = g { gScreen = Travel wanted }
  where
    wanted | length (destinations g) > length towns = length towns
           | otherwise = case gJob g of
               Just j | jbState j == Underway, Deliver i <- jbGoal j -> i
                      | jbState j == Fulfilled -> jbHome j
               _ -> tnId (here g)

-- | The next place in some direction on the map.
towards :: (Float, Float) -> Int -> Game -> Int
towards (ux, uz) i g = case [ (d * (1.6 - along / d), k) | (k, q) <- zip [0 ..] ds, k /= i, let dx = dsX q - dsX from; dz = dsZ q - dsZ from; d = max 1 (sqrt (dx * dx + dz * dz)); along = dx * ux + dz * uz, along > 0.5 * d ] of
  [] -> i
  xs -> snd (minimum xs)
  where
    ds = destinations g
    from = ds !! max 0 (min (length ds - 1) i)

-- | Metres to a place, and minutes to walk there. Roads wind a little.
journey :: Game -> Dest -> (Float, Float)
journey g q = (d, d * 1.25 / 3.2 * 0.2) where p = gPlayer g; d = distTo p (dsX q, plY p, dsZ q)

-- | How far along a journey each stretch of darkness falls, from 0 to 1.
afterDark :: Game -> Dest -> [Float]
afterDark g q = [ f | k <- [1 .. 19 :: Int], let f = fromIntegral k / 20, nightAt (gClock g + realToFrac (f * snd (journey g q))) ]

-- | Walk to a place, unless wolves have other ideas.
setOut :: World -> Dest -> Game -> Game
setOut world q g
  | inDanger world g = say "You cannot set out with enemies about." g
  | d < 120 = say "You are already there." g
  | d > 500, r1 < 0.35, f : _ <- drop (floor (r2 * fromIntegral (length dark))) dark, spot : _ <- stretches f =
      let g' = goTo spot (gClock g + realToFrac (f * minutes)) g3
      in say "Wolves have your scent!" (setMobs (mobsHere g' ++ take 3 (lairsBehind world r3 g')) g')
  | otherwise = say ("You reach " ++ lowerThe (dsName q) ++ " after " ++ hours ++ ".") (goTo (dsArrive q) (gClock g + realToFrac minutes) g3)
  where
    (d, minutes) = journey g q
    dark = afterDark g q
    (r1, g1) = roll g; (r2, g2) = roll g1; (r3, g3) = roll g2
    hours = case round (minutes / 60) :: Int of 0 -> "a short walk"; 1 -> "an hour"; n -> show n ++ " hours"
    p = gPlayer g
    -- The nearest open road to the point the journey has got to.
    stretches f =
      let x = plX p + (dsX q - plX p) * f; z = plZ p + (dsZ q - plZ p) * f
          gap (a, b) = (a - x) * (a - x) + (b - z) * (b - z)
      in case [ c | r <- roads, c@(a, b) <- rdPath r, not (nearVillage a b) ] of
           [] -> []
           cs -> let (a, b) = minimumBy (comparing gap) cs in [(a, b, atan2 (dsX q - a) (dsZ q - b))]
    goTo (x, z, yaw) t h = onPlayer (\v -> v { plX = x, plZ = z, plY = groundOf (wWilds world) x z, plYaw = yaw, plPitch = 0, plVelY = 0, plFatigue = plMaxFatigue v, plMagicka = magickaCap v })
      (setMobs [ m | m <- mobsHere h, mbLook m /= LWolf ] h) { gClock = t, gShots = [], gSwing = Nothing, gCast = Nothing }

-- Jobs -----------------------------------------------------------------------

-- | The crypt the game is currently set in.
cryptSpec :: Game -> CryptSpec
cryptSpec g = case gJob g of
  Just j -> CryptSpec (jbSeed j) (jbTier j) (jbGoal j) (themeAt (jbSite j))
  Nothing -> CryptSpec (gSeed g) 0 Story Veldrane

-- | What the crypt at a site is like, which goes by the land there.
themeAt :: Int -> Theme
themeAt i = if i <= 0 then Veldrane else siteThemes V.! min i (V.length siteThemes - 1)

siteThemes :: V.Vector Theme
siteThemes = V.fromList [ themeIn (landAt (stX s) (stZ s)) | s <- sites ]

themeIn :: Land -> Theme
themeIn l = case l of Vale -> Ossuary; Woods -> Rootbound; Heath -> Barrow; Fen -> Drowned; Highland -> Mine

-- | The only crypt entrance that opens, as an index into 'sites', or -1.
openSite :: Game -> Int
openSite = maybe 0 jbSite . gJob

cryptName :: Game -> String
cryptName = stName . siteAt . openSite

-- | The job the innkeeper here would describe now. Every offer has its own
-- crypt, and consecutive offers are never at the same site.
jobOnOffer :: Game -> Job
jobOnOffer g = Job
  { jbSeed = 1000 + pick 900000 1, jbSite = site, jbTier = tier
  , jbPay = (case goal of Deliver _ -> 30 + 5 * tier; _ -> 60 + 30 * tier) + 5 * pick 8 2 + 10 * round (away / 400)
  , jbHome = tnId t, jbGoal = goal, jbTarget = target, jbState = Underway }
  where
    n = gJobsOffered g
    t = here g
    pick k salt = hashI k (gSeed g + 7000 + salt) n 3
    choose xs salt = xs !! pick (length xs) salt
    tier = min 10 (1 + (charLevel (gPlayer g) - 1 + gJobsDone g) `div` 2)
    -- Mostly the settlement's own crypts, and now and then a neighbour's.
    (nearby, further) = ([ i | (i, s) <- crypts, stTown s == tnId t ], [ i | (i, s) <- crypts, stTown s `elem` map tnId (neighbours t) ])
    crypts = drop 1 (zip [0 ..] sites)
    site = case goal of
      Deliver _ -> -1
      _ | pick 3 9 == 0 -> further !! (n `mod` length further)
        | otherwise -> nearby !! (n `mod` length nearby)
    distance x z = sqrt ((x - tnX t) ^ (2 :: Int) + (z - tnZ t) ^ (2 :: Int))
    away = case goal of Deliver i -> distance (tnX (townAt i)) (tnZ (townAt i)); _ -> distance (stX (siteAt site)) (stZ (siteAt site))
    (goal, target) = case (n + gSeed g) `mod` 4 of
      0 -> (Slay (choose ([LSkeleton, LGhoul] ++ [ LWraith | tier >= 2 ] ++ [ l | tier >= 3, l <- [LLich, LIronbound] ] ++ [ LCaller | tier >= 4 ]) 4), choose ["Old Marrow", "the Pale Warden", "Hollow Bess", "Sir Aldous the Unquiet", "the Gravewright", "Mother Tallow", "the Lame Reeve"] 5)
      1 -> (Fetch, choose ["the Widow's Cup", "the Saltmarsh Chalice", "the Bellfounder's Goblet", "the Bishop's Cup", "the Wedding Cup of Harrow"] 6)
      2 -> (Deliver (tnId (choose (take 8 (drop 1 (sortOn (\o -> distance (tnX o) (tnZ o)) towns))) 10)), choose ["a sealed letter", "a locked casket", "a crate of medicines", "a bundle of deeds", "a wrapped blade", "a purse of rents"] 11)
      _ -> let who = pick 6 7 in (Rescue (LVillager who), choose (if odd who then ["Maud", "Elsbeth", "Rowena"] else ["Osric", "Wat", "Piers"]) 8)

-- | What strikes whoever goes into a crypt.
airOf :: Theme -> String
airOf t = case t of
  Veldrane -> "The air turns cold and stale."
  Ossuary -> "Bones are stacked to the ceiling. The air is dry and old."
  Rootbound -> "Roots have broken in. It smells of earth and rot."
  Barrow -> "Dust hangs over the old kings' stones."
  Drowned -> "Water drips in the dark, and slime coats the walls."
  Mine -> "Cold comes off the bare rock. Something glitters in it."

innkeeper :: String -> Maybe Service -> Game -> Game
innkeeper s svc g = g { gScreen = Talk (tnTavern (here g)) s svc }

showOffer :: Game -> Game
showOffer g = innkeeper (jobPitch (jobOnOffer g)) (Just JobOffer) g

jobPitch :: Job -> String
jobPitch j = case jbGoal j of
  Deliver i -> let o = townAt i in "\"I've " ++ jbTarget j ++ " that has to get to " ++ lowerThe (tnTavern o) ++ " in " ++ tnName o ++ ", " ++ bearingName (tnX o - tnX t) (tnZ o - tnZ t) ++ ". They'll pay you " ++ show (jbPay j) ++ " gold when they have it. Don't open it.\""
  _ -> "\"" ++ story ++ " It's " ++ lies ++ ". Pays " ++ show (jbPay j) ++ " gold.\" (Danger " ++ show (jbTier j) ++ " of 10)"
  where
    t = townAt (jbHome j)
    site = siteAt (jbSite j)
    lies | stTown site == jbHome j = stWhere site
         | otherwise = "near " ++ tnName (townAt (stTown site)) ++ ", " ++ bearingName (stX site - tnX t) (stZ site - tnZ t)
    place = lowerThe (stName site)
    story = case jbGoal j of
      Slay l -> "Something has moved into " ++ place ++ ". They call it " ++ jbTarget j ++ ", " ++ withArticle (kindOf l) ++ " and stronger than most. " ++ (case l of LWraith -> "Bring silver or fire."; LIronbound -> "Bring a mace, and don't count on spells."; _ -> "Put it down.")
      Rescue _ -> jbTarget j ++ " went into " ++ place ++ " on a dare and hasn't come out. Find them, and clear the way home."
      _ -> capital (jbTarget j) ++ " lies in the deepest room of " ++ place ++ ", and the family wants it back."
    kindOf l = if l == LLich then "dead sorcerer" else nameOf l

lowerThe, capital :: String -> String
lowerThe s = if "The " `isPrefixOf` s then 't' : drop 1 s else s
capital s = case s of (c : cs) -> toUpper c : cs; [] -> []

passOver :: Game -> Game
passOver g = g { gJobsOffered = gJobsOffered g + 1 }

-- | Accept the job on offer: its crypt replaces the last one, along with any
-- mark set in there.
takeJob :: Game -> Game
takeJob g = (if lost then say "You feel your mark fade away." else id) $ say ("Your compass points to " ++ target ++ ".") g'
    { gMobs = M.insert Crypt (mobsIn spec crypt) (gMobs g), gItems = M.insert Crypt (itemsIn crypt) (gItems g) }
  where
    lost = fmap mkArea (gMark g) == Just Crypt
    g' = passOver g { gJob = Just (jobOnOffer g), gDoors = M.empty, gTraps = M.empty, gSeen = S.empty, gMark = if lost then Nothing else gMark g }
    target = case jbGoal (jobOnOffer g) of Deliver i -> tnName (townAt i); _ -> lowerThe (cryptName g')
    spec = cryptSpec g'
    crypt = buildCrypt spec

closeJob :: Game -> Game
closeJob g = g { gJob = fmap (\j -> j { jbState = Closed }) (gJob g) }

getPaid :: Job -> Game -> Game
getPaid j g = say ("You are paid " ++ show (jbPay j) ++ " gold.")
  (onPlayer (\p -> p { plGold = plGold p + jbPay j }) (closeJob g) { gJobsDone = gJobsDone g + 1 })

fulfil :: String -> Game -> Game
fulfil s g = say (s ++ " Return to " ++ lowerThe (tnTavern (townAt (maybe 0 jbHome (gJob g)))) ++ ".") g { gJob = fmap (\j -> j { jbState = Fulfilled }) (gJob g) }

meetCaptive :: Job -> Game -> Game
meetCaptive j g
  | jbState j == Underway = speak "\"You came! I thought I'd die down here. Go on ahead, and I'll follow the way you cleared.\"" (fulfil (jbTarget j ++ " is safe.") g)
  | otherwise = speak "\"Go on, I'm right behind you.\"" g
  where speak s h = h { gScreen = Talk (jbTarget j) s Nothing }

-- | Notice when a hunted monster has been killed.
checkQuarry :: Game -> Game
checkQuarry g = case (gJob g, M.lookup Crypt (gMobs g)) of
  (Just j, Just (m : _)) | Slay _ <- jbGoal j, jbState j == Underway, mbState m == Dead -> fulfil "It is done." g
  _ -> g

-- | Where the current quest leads, for the compass and map.
objective :: World -> Game -> Maybe (Float, Float)
objective world g
  | gArea g == Crypt = if done then let (x, _, z) = lvLead (wCrypt world) (playerAt (gPlayer g)) in Just (x, z) else Nothing
  | otherwise = case gJob g of
      Just j | jbState j == Underway, Deliver i <- jbGoal j -> tavern (townAt i)
             | jbState j == Underway -> gate
             | jbState j == Fulfilled -> tavern (townAt (jbHome j))
             | otherwise -> tavern (here g)
      Nothing -> case gQuest g of
        Seeking -> gate
        Rewarded -> tavern home
        _ -> case [ (mbX m, mbZ m) | m <- M.findWithDefault [] Wilds (gMobs g), mbLook m == LElder ] of (p : _) -> Just p; [] -> Nothing
  where
    done = maybe (gQuest g == Recovered) ((== Fulfilled) . jbState) (gJob g)
    gate = portal (EnterCrypt (openSite g)) (wWilds world)
    -- Once inside, to whoever keeps the bar.
    tavern t | gArea g == Indoors, here g `is` t, p : _ <- [ (mbX m, mbZ m) | m <- mobsHere g, mbLook m == LInnkeeper ] = Just p
             | otherwise = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds world), ptService q == Tavern, fst (townNear (ptX q) (ptZ q)) `is` t ] of (p : _) -> Just p; [] -> Nothing
    is a b = tnId a == tnId b
    portal s lv = case [ (ptX q, ptZ q) | q <- lvPortals lv, ptService q == s ] of (p : _) -> Just p; [] -> Nothing

-- | How much harder monsters hit in tougher crypts.
menace :: Game -> Float
menace g = if gArea g == Crypt then 1 + 0.07 * fromIntegral (csTier (cryptSpec g)) else 1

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

-- | Magicka used by a casting.
spellCost :: Spell -> Float
spellCost s = case s of Firebolt -> 8; Frostbind -> 12; TrueSight -> 15; Recall -> 20

-- | The most magicka the player can have now. True Sight keeps hold of what it
-- cost for as long as it lasts, or the quick refill would make it free.
magickaCap :: Player -> Float
magickaCap p = plMaxMagicka p - (if plSight p then spellCost TrueSight else 0)

-- | Does True Sight show the player this creature? It reaches through walls
-- and disguises, for thirty metres.
revealed :: Game -> Mob -> Bool
revealed g m = plSight p && mbState m /= Dead && distTo p (mobAt m) < 30 where p = gPlayer g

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

-- | How far a blink goes, in metres, if nothing is in the way.
blinkReach :: Float
blinkReach = 6

-- | Where a blink the way the player is moving, or else forwards, would end.
-- It passes creatures, but goes round or stops at whatever a walker would.
blinkTo :: World -> Input -> Game -> (Float, Float, Float)
blinkTo world inp g = iterate stride (plX p, plY p, plZ p) !! strides
  where
    p = gPlayer g
    strides = 40 :: Int
    (f, s) = if abs (inForward inp) + abs (inStrafe inp) < 0.01 then (1, 0) else (inForward inp, inStrafe inp)
    k = blinkReach / fromIntegral strides / sqrt (f * f + s * s)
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
    learn | inDanger world g = study
          | otherwise = id
    (x, y, z) = blinkTo world inp g

-- | Learn from a spell well used.
study :: Game -> Game
study = practise plDestruction (\v q -> q { plDestruction = v }) 0.8

-- | Pay for a spell and learn from it. Bolts teach nothing until they hit
-- something; see 'moveShots'.
spend :: Spell -> Game -> Game
spend s g = (if s `elem` [Firebolt, Frostbind] then id else study)
  (onPlayer (\q -> q { plMagicka = plMagicka q - spellCost s }) g { gCast = Just 0 })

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
        g { gArea = mkArea k, gShots = [], gSwing = Nothing, gBlink = blinkCooldown, gDoors = foldr open (gDoors g) (zip [0 ..] (V.toList (lvDoors (level world (mkArea k))))) }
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
           | plMagicka p < spellCost spell = say "You do not have enough magicka." h
           | spell == Recall, Just k <- gMark h = h { gScreen = Talk "Recall" ("You feel the pull of your mark: " ++ mkName k ++ ".") (Just MarkMenu) }
           | otherwise = work (spend spell h)
    work h = case spell of
      TrueSight -> say "Nothing can hide from you." (onPlayer (\q -> q { plSight = True }) h)
      Recall -> setMark h
      _ -> h { gShots = bolt : gShots h }
    bolt = Shot hx hy hz ((ax - hx) * k) ((ay - hy) * k) ((az - hz) * k) shotLife spell True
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
            | otherwise = say "You drink a healing potion." (onPlayer (\q -> q { plPotions = plPotions q - 1, plHealth = min (plMaxHealth q) (plHealth q + 30) }) h)

-- Combat ---------------------------------------------------------------------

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
        let (landed, h') = foldl (hit d) (False, h) ((nearest, True) : [ (o, False) | d `elem` [SwingLeft, SwingRight], o <- others ])
            learn = practise plBlade (\v q -> q { plBlade = v })
        in if landed then learn 0.9 h' else say "You miss." (learn 0.2 h')
    hit d (landed, h) ((i, m), first)
      | r1 < chance = (True, damageMob i dmg (maybe id say (if first then feel else Nothing) h2))
      | otherwise = (landed, rouse i h2)
      where
        (r1, h1) = roll h; (r2, h2) = roll h1
        (accuracy, power) = case d of SwingDown -> (-10, 1.35); SwingUp -> (12, 0.8); _ -> (0, if first then 1 else sweepShare)
        chance = (plBlade p + 35 + accuracy - armourOf (mbLook m)) / 100
        (bite, feel) = weaponBite (plWeapon p) m
        (least, spread) = baseDamage
        dmg = (least + spread * r2) * power * weaponPower (plWeapon p) * (1 + plBlade p / 150) * bite
    inReach d (_, m) = mbState m /= Dead && hostile (mbLook m) && distTo p (mobAt m) < reachOf d
      && angleOff p (mbX m) (mbZ m) < 0.65 && sightline world g (headAt (playerAt p)) (headAt (mobAt m))
    rouse i h = setMobs [ if j == i && mbState m == Calm then m { mbState = Hunting } else m | (j, m) <- zip [0 ..] (mobsHere h) ] h

damageMob :: Int -> Float -> Game -> Game
damageMob i dmg g = foldr say (spill (setMobs (map snd results) g)) [ "You have slain " ++ victim j (mbLook m) ++ "." | (j, (True, m)) <- zip [0 :: Int ..] results ]
  where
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

-- | Take a blow on a held weapon that lets some share through. That is
-- tiring, and an exhausted player's guard gives way.
takeOnGuard :: Float -> Float -> Game -> Game
takeOnGuard lets raw g
  | plFatigue (gPlayer g) < cost = say "You are too tired to hold your guard." (hurtPlayer raw g { gGuard = (gGuard g) { gdUp = Nothing, gdRest = guardRest } })
  | otherwise = jolt 1 (hurtPlayer (raw * lets) (onPlayer (\p -> p { plFatigue = plFatigue p - cost }) g))
  where cost = raw * 0.8

hurtPlayer :: Float -> Game -> Game
hurtPlayer raw g = harm (raw * armourLets (plArmour (gPlayer g))) g

-- | Whatever they are wearing.
harm :: Float -> Game -> Game
harm dmg g = onPlayer (\p -> p { plHealth = max 0 (plHealth p - dmg) }) g { gHurt = min 1 (gHurt g + 0.35 + dmg / 30) }

-- | Wolves hunt outdoors at night, and keep away from the village.
wolvesBold :: Game -> Bool
wolvesBold g = isNight g && gArea g == Wilds && not (nearVillage (plX p) (plZ p)) where p = gPlayer g

-- | Too close to any settlement for beasts.
nearVillage :: Float -> Float -> Bool
nearVillage x z = let (t, d) = townNear x z in d < townRadius (tnKind t) + 11

-- | The settlement the player is in, or the nearest one.
here :: Game -> Town
here g = fst (townNear (plX p) (plZ p)) where p = gPlayer g

-- | Coming up to another settlement, meet its people. Those of the last one
-- are forgotten, but wolves on the player's trail are not.
gather :: Game -> Game
gather g
  | gArea g /= Wilds || tnId t == gTown g || d > townRadius (tnKind t) + 120 = g
  | otherwise = setMobs (folk ++ [ m | m <- mobsHere g, mbLook m == LWolf ]) g { gTown = tnId t }
  where
    p = gPlayer g
    (t, d) = townNear (plX p) (plZ p)
    folk = [ Mob l x (groundAt x z) z (maxHealthOf l) (hash 3 i 0) 0 False [] Calm | (i, (l, x, z)) <- zip [0 ..] (folkOf t) ]

-- | Now and then a wolf pack picks up the player's trail, given the time
-- before this step. A pack left far behind is forgotten.
prowl :: World -> Double -> Game -> Game
prowl world before g
  | gArea g /= Wilds = g
  | not (null wolves) = if all far wolves then setMobs others g else g
  | not (wolvesBold g) || beat before == beat (gClock g) = g
  | r1 < 0.25 && length lairs >= 2 = setMobs (others ++ take (if r3 < 0.5 then 2 else 3) lairs) g3
  | otherwise = g1
  where
    p = gPlayer g
    (wolves, others) = partition ((== LWolf) . mbLook) (mobsHere g)
    far m = distTo p (mobAt m) > 60
    beat t = floor (t / 5) :: Int  -- every 25 seconds of play
    (r1, g1) = roll g; (r2, g2) = roll g1; (r3, g3) = roll g2
    lairs = lairsBehind world r2 g

-- | Places for a pack to come from: behind the player, a few metres apart.
lairsBehind :: World -> Float -> Game -> [Mob]
lairsBehind world r g = [ Mob LWolf x y z (maxHealthOf LWolf) 0 0 False [] Hunting | k <- [0 .. 7]
            , let a = plYaw p + pi + (r - 0.5) * 1.5 + (k - 3.5) * 0.14, let x = plX p + 24 * sin a, let z = plZ p + 24 * cos a, let y = groundOf (wWilds world) x z
            , not (nearVillage x z), not (blockedAt world g x y z), null (lvObstacles (wWilds world) x z) ]
  where p = gPlayer g

moveMobs :: World -> Float -> Game -> Game
moveMobs world dt g0 = foldl act g0 (zip [0 ..] (mobsHere g0))
  where
    act g (i, m0)
      -- The dead only finish falling. One may have been raised this turn.
      | mbState m0 == Dead = if mbAnim m0 > 1 then g else setMobs [ if j == i then o { mbAnim = mbAnim o + dt } else o | (j, o) <- zip [0 ..] (mobsHere g) ] g
      | d > 60 = g
      | Frozen t <- mbState m0 = put m0 { mbState = if t > dt then Frozen (t - dt) else Hunting, mbPath = [] } g
      | l == LWolf && not (wolvesBold g) = put (flee m { mbState = Calm }) g
      | hostile l = hunt
      | otherwise = wander
      where
        -- An earlier mob's turn never changes this one, so m0 is current. The
        -- exception is being raised from the dead, and then this turn is lost.
        l = mbLook m0
        m = m0 { mbAnim = mbAnim m0 + dt }
        p = gPlayer g
        d = distTo p (mobAt m)
        lv = level world (gArea g)
        put q = setMobs [ if j == i then q else o | (j, o) <- zip [0 :: Int ..] (mobsHere g) ]
        sees = d < 15 && sightline world g (headAt (mobAt m)) (headAt (playerAt p))
        levelWith = abs (mbY m - plY p) < 1.6
        -- Wraiths drift over water.
        walk yaw pace q = let speed = if mbLook q == LWraith then pace else pace * wading world g (mobAt q) in stride yaw speed q
        stride yaw speed q =
          let to = slide world g mobRadius warily (mbY q) (mbX q, mbZ q) (sin yaw * speed * dt, cos yaw * speed * dt)
              crowded (x, z) = or [ mbState o /= Dead && (mbX o - x) ^ (2 :: Int) + (mbZ o - z) ^ (2 :: Int) < 0.5 && not (storeysApart (mbY o) (mbY q))
                                  | (j, o) <- zip [0 ..] (mobsHere g), j /= i ]
              (x', z') = if crowded to && not (crowded (mbX q, mbZ q)) then (mbX q, mbZ q) else to
          in q { mbX = x', mbY = footing world g (mbY q) x' z', mbZ = z', mbYaw = yaw }
        -- Straight away from the player.
        flee = veer (toPlayer + pi)
        -- One way, or aside if something is there.
        veer yaw q = case [ q' | a <- [0, 0.8, -0.8, 1.6, -1.6], let q' = walk (yaw + a) (speedOf l) q
                      , abs (mbX q' - mbX q) + abs (mbZ q' - mbZ q) > 0.3 * speedOf l * dt ] of
          (q' : _) -> q'
          [] -> q
        -- Towards the player, or some way along if it is far to walk, round
        -- whatever is in the way. The route is looked
        -- up again every so often, as everyone moves, and whenever it runs out.
        -- Creatures take turns at it, to spread the work.
        chase = case way of
          (x, z) : _ -> walk (atan2 (x - mbX m) (z - mbZ m)) (min (speedOf l) (distFrom (x, z) / dt)) m { mbPath = way }
          [] -> walk toPlayer (speedOf l) m { mbPath = [] }
          where
            way | fracOf (mbAnim m / routeEvery + 0.38 * fromIntegral i) < dt / routeEvery || null left && not (null (mbPath m)) =
                    if aim == playerAt p then route spotsAt (\q -> sightline world g (headAt q) (headAt (playerAt p))) (mobAt m) aim
                      else case route spotsAt (const True) (mobAt m) aim of [] -> [(ax, az)]; ps -> ps
                | otherwise = left
            aim@(ax, _, az) | sees && not (storeysApart (mbY m) (plY p)) = playerAt p
                            | otherwise = lvWay lv (\j -> doorOpenness g j < 0.6) (mobAt m) (playerAt p)
            left = dropWhile ((< 0.05) . distFrom) (mbPath m)
        distFrom (x, z) = sqrt ((mbX m - x) ^ (2 :: Int) + (mbZ m - z) ^ (2 :: Int))
        spotsAt x z
          | or [ lvDeep lv a b | (a, b) <- underBody mobRadius x z ] = []
          | otherwise =
              [ Spot stand least most [ c | c@(a, b, near) <- [ (obX o, obZ o, obRadius o + mobRadius) | o <- lvObstacles lv x z ] ++ [ (mbX o, mbZ o, 0.72) | o <- others, not (storeysApart (mbY o) stand) ], abs (a - x) < near + 1, abs (b - z) < near + 1 ]
              | y <- lvFloors lv x z, Just (least, stand, most) <- [underfoot world g mobRadius warily (x, y, z)] ]
        -- A little more room than 'walk' insists on. Those on the move will be
        -- elsewhere by the time this one gets there, unless they are close.
        others = [ o | (j, o) <- zip [0 ..] (mobsHere g), j /= i, mbState o /= Dead, mbState o /= Hunting || distFrom (mbX o, mbZ o) < 3 ]
        toPlayer = atan2 (plX p - mbX m) (plZ p - mbZ m)
        hunt = case mbState m of
          Calm | l == LMimic -> put (if d < 1.8 && levelWith && sees then m { mbState = Winding 0.35 } else m) g  -- sprung, so quicker than its later blows
               | sees && d < 12 -> put m { mbState = Hunting } g
               | otherwise -> put m { mbAnim = mbAnim m0 } g
          Hunting
            | l == LWolf && d <= 40 && not myTurn -> put (veer circling m) g
            | l == LCaller && fracOf (mbAnim m / 6) < dt / 6 && not (null bodies) -> put m { mbState = Winding riteTime } g
            | d < 1.9 && levelWith && sees -> put m { mbState = Winding (windUp l) } g
            | l == LLich && sees && maybe False (\t -> t >= 0 && t < dt) (casting d m) -> put m g { gShots = hex : gShots g }
            | d > (if l == LWolf then 40 else 26) -> put m { mbState = Calm } g
            | l == LCaller && sees && d < 9 -> put (if chanting d m then m else flee m) g
            | d < 1.3 -> put m g
            | otherwise -> put chase g
          Winding t
            | t > dt -> put m { mbState = Winding (t - dt) } g
            | l == LCaller, (j, _) : _ <- bodies -> raise j (put m { mbState = Striking 0.5 } g)
            -- Timing comes before luck, so that no dodge wastes a good block.
            | d < 2.4 && levelWith && block == TimedBlock -> say (if l == LIronbound then "You turn the blow aside, and its visor drops open." else "You turn the blow aside.") (jolt 2 (put spent { mbState = Reeling reelTime } g))
            | d < 2.4 && levelWith ->
                let (r1, g1) = roll (put spent { mbState = Striking (if l == LWolf then 0.4 + wolfRetreat else 0.5) } g); (r2, g2) = roll g1
                    meet = if block == HeldBlock then takeOnGuard (guardLets (plWeapon p)) else hurtPlayer
                in if r1 < 0.78 - plAthletics p / 300 then sap (meet (damageOf l * drunk * menace g * (0.5 + r2)) g2) else say "You dodge the blow." g2
            | otherwise -> put spent { mbState = Striking 0.4 } g
          Striking t
            | l == LWolf && t > dt && t < wolfRetreat -> put (flee m { mbState = Striking (t - dt) }) g
            | t > dt -> put m { mbState = Striking (t - dt) } g
            | otherwise -> put m { mbState = Hunting } g
          -- Stumbling back a step first, though not out of reach.
          Reeling t
            | t > dt -> put (if t > reelTime - 0.25 then (walk (toPlayer + pi) 1 m) { mbYaw = mbYaw m } else m) { mbState = Reeling (t - dt) } g
            | otherwise -> put m { mbState = Hunting } g
          _ -> g  -- the frozen and the dead were dealt with above
        block = guardAgainst (mbX m) (mbZ m) g
        -- An ironbound puts what it drank into its next blow, landed or not.
        spent = m { mbCharged = False }
        drunk = if mbCharged m then 1.5 else 1
        -- A wraith's touch drains magicka.
        sap | l == LWraith = say "The wraith's touch drains your magicka." . onPlayer (\q -> q { plMagicka = max 0 (plMagicka q - 12) })
            | otherwise = id
        -- The pack takes turns to lunge, with a pause after everyone has had
        -- one. The rest circle leftwards, the way their sprites face.
        pack = [ j | (j, o) <- zip [0 ..] (mobsHere g), mbLook o == LWolf, mbState o `notElem` [Calm, Dead] ]
        myTurn = take 1 (drop (floor (gClock g / 0.4) `mod` (length pack + 1)) pack) == [i]
        circling = toPlayer + pi / 2 + max (-1.5) (min 1.5 ((5 - d) * 0.6))
        -- Fallen servants a gravecaller can reach, nearest first. The first
        -- creature in a crypt is a job's quarry, and stays dead.
        bodies = sortOn (\(_, o) -> apart o)
          [ (j, o) | (j, o) <- zip [0 :: Int ..] (mobsHere g), j > 0, mbState o == Dead, mbLook o `elem` [LSkeleton, LGhoul]
          , apart o < 12, sightline world g (headAt (mobAt m)) (headAt (mobAt o)) ]
        apart o = between (mobAt o) (mobAt m)
        raise j h = say "The gravecaller raises the dead!"
          (setMobs [ if k == j then o { mbState = Hunting, mbHealth = 0.5 * maxHealthOf (mbLook o) } else o | (k, o) <- zip [0 ..] (mobsHere h) ] h)
        hex = let k = 8 / max 0.1 d; y = mbY m + 1.5
              in Shot (mbX m) y (mbZ m) ((plX p - mbX m) * k) ((plY p + 1.3 - y) * k) ((plZ p - mbZ m) * k) shotLife Firebolt False
        wander
          | l == LElder || gArea g /= Wilds || d < 3 = put m { mbAnim = 0 } g
          | otherwise =
              -- Pick a new heading every few seconds; stand still a third of the time.
              let beat = ffloor (mbAnim m / 4) + i * 57
                  yaw = hash 881 beat i * 2 * pi
                  town = townAt (gTown g)
                  (hx, hz) = halfExtent (tnKind town)
                  home' = atan2 (tnX town - mbX m) (tnZ town - mbZ m)
                  far = abs (mbX m - tnX town) > hx - 10 || abs (mbZ m - tnZ town) > hz + 2
              in if hash 882 beat i < 0.33 then put m g else put (walk (if far then home' else yaw) (speedOf l) m) g

-- | How far a creature's body reaches from its middle, for walls and props.
mobRadius :: Float
mobRadius = 0.35

-- | Seconds between looks for a way round to the player.
routeEvery :: Float
routeEvery = 0.3

-- | Seconds of warning a creature gives before a blow lands.
windUp :: Look -> Float
windUp l = case l of LRat -> 0.35; LWolf -> 0.4; LGhoul -> 0.65; LWraith -> 0.55; LLich -> 0.5; LCaller -> 0.5; LIronbound -> 0.7; _ -> 0.45

-- | Seconds since a hunting lich last threw fire at someone so many metres off, or
-- until it does as a negative number. Nothing between times, or out of range.
casting :: Float -> Mob -> Maybe Float
casting d m
  | mbLook m /= LLich || mbState m /= Hunting || d <= 4 || d >= 14 = Nothing
  | t < 0.5 = Just t
  | t > every - windUp LLich = Just (t - every)
  | otherwise = Nothing
  where
    every = 2.6
    t = fracOf (mbAnim m / every) * every

-- | Whether a gravecaller so many metres off keeps its distance, and chants. It
-- backs away from anyone closer.
chanting :: Float -> Mob -> Bool
chanting d m = mbLook m == LCaller && mbState m == Hunting && d >= 5 && d < 9

-- | Seconds a gravecaller takes to raise the dead.
riteTime :: Float
riteTime = 0.9

-- | Seconds a creature is off balance after its blow is turned aside.
reelTime :: Float
reelTime = 1.1

-- | Seconds a wolf spends darting away after a bite.
wolfRetreat :: Float
wolfRetreat = 1

fracOf :: Float -> Float
fracOf x = x - fromIntegral (ffloor x)

-- | In steps short enough that nothing thin is skipped over.
moveShots :: World -> Float -> Game -> Game
moveShots world dt g = iterate (flight world (dt / fromIntegral n)) g !! n
  where n = max 1 (ceiling (dt * boltSpeed / 0.2)) :: Int

flight :: World -> Float -> Game -> Game
flight world dt g0 = foldl go g0 { gShots = [] } (gShots g0)
  where
    go g s
      | shLife s <= 0 || stopsBolt world g x y z = g
      | shMine s, i : _ <- struckAt g x y z, any warded (take 1 (drop i (mobsHere g))) =
          study $ say "The ironbound drinks your spell."
            (setMobs [ if j == i then m { mbCharged = True, mbState = if mbState m == Calm then Hunting else mbState m } else m | (j, m) <- zip [0 ..] (mobsHere g) ] g)
      | shMine s, i : _ <- struckAt g x y z = study $ case shSpell s of
          Firebolt -> damageMob i dmg g'
          Frostbind -> setMobs [ if j == i then m { mbState = Frozen (frostTime p) } else m | (j, m) <- zip [0 ..] (mobsHere g) ] g
          _ -> g  -- the others are not thrown
      | not (shMine s), distTo p (x, y, z) < 0.6, y > plY p, y < plY p + 2 = case guardAgainst (plX p - shDX s) (plZ p - shDZ s) g of
          TimedBlock -> say "You knock the fire back." (jolt 2 g { gShots = Shot x y z (-(shDX s)) (-(shDY s)) (-(shDZ s)) shotLife (shSpell s) True : gShots g })
          HeldBlock -> takeOnGuard 0.8 burn g'  -- steel does little against flames
          Unguarded -> hurtPlayer burn g'
      | otherwise = g { gShots = s { shX = x, shY = y, shZ = z, shLife = shLife s - dt } : gShots g }
      where
        p = gPlayer g
        x = shX s + shDX s * dt; y = shY s + shDY s * dt; z = shZ s + shDZ s * dt
        (r, g') = roll g
        dmg = 9 + 9 * r + plDestruction p / 8
        burn = (6 + 8 * r) * menace g

-- | Living monsters whose bodies contain a point.
struckAt :: Game -> Float -> Float -> Float -> [Int]
struckAt g x y z =
  [ i | (i, m) <- zip [0 ..] (mobsHere g), hostile (mbLook m), mbState m /= Dead
  , (mbX m - x) ^ (2 :: Int) + (mbZ m - z) ^ (2 :: Int) < 0.45
  , let h = y - mbY m, h > -0.1, h < bodyHeight m ]

pickUp :: Game -> Game
pickUp g = foldl collect g { gItems = M.insert (gArea g) rest (gItems g) } taken
  where
    p = gPlayer g
    (taken, rest) = partition (\i -> distTo p (itX i, itY i, itZ i) < 1) (M.findWithDefault [] (gArea g) (gItems g))
    collect h i = case itLoot i of
      LootGold n -> say ("You find " ++ show n ++ " gold.") (onPlayer (\q -> q { plGold = plGold q + n }) h)
      LootPotion -> say "You find a healing potion." (onPlayer (\q -> q { plPotions = plPotions q + 1 }) h)
      LootRelic | Just j <- gJob h -> if jbState j == Underway then fulfil ("You have " ++ jbTarget j ++ "!") h
                                        else say ("You have " ++ jbTarget j ++ ", but gave up the job.") h
      LootRelic -> say "You have the Ashen Chalice! Return to the elder." h { gQuest = Recovered }

-- | Mark crypt cells near the player as seen, for the automap.
explore :: World -> Game -> Game
explore world g
  | gArea g /= Crypt || S.member (cx, cz, k) (gSeen g) && S.member (cx + 1, cz + 2, k) (gSeen g) = g
  | otherwise = g { gSeen = foldr S.insert (gSeen g) [ (cx + i, cz + j, k) | i <- [-2 .. 2], j <- [-2 .. 2] ] }
  where
    p = gPlayer g
    cx = ffloor (plX p / 2.5); cz = ffloor (plZ p / 2.5)
    k = lvStorey (wCrypt world) (playerAt p)

checkDeath :: Game -> Game
checkDeath g = if plHealth (gPlayer g) <= 0 then g { gScreen = Slain } else g

questLine :: Game -> String
questLine g = case gJob g of
  Just j | jbState j == Fulfilled -> let t = townAt (jbHome j) in "Collect your pay at " ++ lowerThe (tnTavern t) ++ " in " ++ tnName t ++ "."
         | jbState j == Underway -> case jbGoal j of
             Slay _ -> "Slay " ++ jbTarget j ++ inside j
             Rescue _ -> "Find " ++ jbTarget j ++ inside j
             Deliver i -> "Take " ++ jbTarget j ++ " to " ++ lowerThe (tnTavern (townAt i)) ++ " in " ++ tnName (townAt i) ++ "."
             _ -> "Recover " ++ jbTarget j ++ inside j
         | otherwise -> "Jobs done: " ++ show (gJobsDone g) ++ ". Any tavern may have more work."
  Nothing -> storyLine g
  where inside j = let s = siteAt (jbSite j) in " in " ++ lowerThe (stName s) ++ ", near " ++ tnName (townAt (stTown s)) ++ "."

storyLine :: Game -> String
storyLine g = case gQuest g of
  Unasked -> "Speak with Elder Maerwyn at the crossroads."
  Seeking -> "Recover the Ashen Chalice from the crypt to the north."
  Recovered -> "Return the Ashen Chalice to Elder Maerwyn."
  Rewarded -> "The Ashen Chalice is home. Ask at the Drowned Lantern for work."
