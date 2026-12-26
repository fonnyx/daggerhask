-- | What a game consists of, and the small things that every rule needs.
module Daggerhask.Game.State
  ( World (..), level, Armour (..), Enchantment (..), Charm (..), Ring (..), Spell (..), Player (..), MobState (..), Mob (..), Shot (..), nobody, Item (..)
  , Guard (..), Flow (..), noFlow, DoorState (..), Screen (..), Mark (..), Quest (..), JobState (..), Job (..), Wish (..)
  , Game (..), Member (..), member, members, playerOf, party, seenBy, asEach, asIn, fellowsIn, living, livingIn, downed
  , Input (..), noInput, charLevel, isNight, nightAt, roll, withArticle, say, sayHere, sayAll, onPlayer, mobsHere, setMobs, shotsHere, dropShots
  , practise, playerAt, mobAt, headAt, between, distTo, angleOff, wrap, lowerThe, capital, fracOf
  ) where

import Prelude hiding (atan2)
import Data.Char (toUpper)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

import Daggerhask.Dungeon (CryptSpec (..), Goal (..))
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Sprites (Look (..), SwingDir (..), Weapon (..))
import Daggerhask.Trig (atan2)
import Daggerhask.World

-- | Static levels, rebuilt from the seed rather than saved.
data World = World { wWilds, wCrypt, wIndoors :: Level, wSpec :: CryptSpec }

level :: World -> Area -> Level
level w Wilds = wWilds w
level w Crypt = wCrypt w
level w Indoors = wIndoors w

-- | Body armour, from worst to best.
data Armour = Clothes | Leather | Chain | Plate
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | What a weapon can be enchanted with. Flame adds fire to every hit, Reaping
-- gives a sweep its full force on everyone, and Riposte doubles a blow that
-- comes soon after a perfectly timed block.
data Enchantment = Flame | Reaping | Riposte
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | An enchantment on a weapon, and how many more times it will work.
data Charm = Charm { chKind :: !Enchantment, chLeft :: !Int } deriving (Eq, Show, Read)

data Ring = LongStep | Feather | Bulwark | LastBreath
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
  , plHealing :: !Float    -- ^ health still to come from potions already drunk
  , plWeapon :: !Weapon    -- ^ the one in hand
  , plPack :: [Weapon]     -- ^ weapons owned, oldest first; see 'carried'
  , plCharms :: M.Map Weapon Charm
  , plRings, plWorn :: [Ring]  -- ^ rings owned, oldest first, and those on a finger
  , plDim :: !Bool         -- ^ whether Last Breath has gone dark, until a chapel relights it
  , plArmour :: !Armour
  , plSpell :: !Spell      -- ^ the one that casting uses
  , plSight :: !Bool       -- ^ whether True Sight is on
  , plSlashing, plBludgeoning, plStabbing :: !Float  -- ^ skills, rising with use; see 'weaponSkill'
  , plAthletics, plMysticism, plDestruction :: !Float
  } deriving (Eq, Show, Read)

-- | Seconds left of drawing back for a blow, of recovering from one, of being
-- off balance after the player turned one aside, or of being held in ice.
data MobState = Calm | Hunting | Winding !Float | Striking !Float | Reeling !Float | Frozen !Float | Dead
  deriving (Eq, Show, Read)

data Mob = Mob
  { mbLook :: !Look, mbX, mbY, mbZ, mbHealth, mbAnim, mbYaw :: !Float
  , mbCharged :: !Bool     -- ^ whether an ironbound has drunk a spell since its last blow
  , mbPath :: [(Float, Float)]  -- ^ where to walk next to get round something in the way; see 'route'
  , mbId :: !Int           -- ^ its own number among those in its area, whoever else comes and goes; see 'folkId'
  , mbPrey :: !Int         -- ^ the player that it last had its mind on
  , mbState :: !MobState }
  deriving (Eq, Show, Read)

data Shot = Shot
  { shX, shY, shZ, shDX, shDY, shDZ, shLife :: !Float
  , shWild :: !Bool   -- ^ whether a trap spat it, so that it burns whoever is in the way
  , shSpell :: !Spell
  , shFrom :: !Int    -- ^ the player who threw it, or 'nobody'
  , shArea :: !Area
  , shMine :: !Bool }  -- ^ whether it is a player's, and hurts only monsters
  deriving (Eq, Show, Read)

-- | In place of a player, where there is none.
nobody :: Int
nobody = -1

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

data Screen = Title | Playing | Sheet | Inventory | Rings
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

-- | Something that takes everyone's time, and so happens only when the whole
-- party has asked for it.
data Wish
  = RestUntil !Float  -- ^ minutes since midnight
  | JourneyTo String  -- ^ the name of the place
  deriving (Eq, Show, Read)

-- | A game as one of its players sees it. The fields that 'Member' has as well
-- are that player's own, and everything else belongs to the whole party.
-- 'seenBy' turns to another player, so rules need only ever deal with one.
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
  , gPoise :: !Float                   -- ^ seconds left in which a riposte can follow a perfectly timed block
  , gMark :: Maybe Mark
  , gQuest :: Quest
  , gSeen :: S.Set (Int, Int, Int)     -- ^ explored crypt cells: x, z and storey
  , gJob :: Maybe Job
  , gJobsDone, gJobsOffered :: !Int
  , gTown :: !Int                      -- ^ the settlement whose people are about because of this player
  , gLayout :: !Int                    -- ^ see 'cryptLayout'
  , gHelping :: Maybe (Int, Float)     -- ^ the fallen player that this one is helping up, and for how many seconds
  , gWish :: Maybe Wish                -- ^ what this player has asked the others to join in
  , gSelf :: !Int                      -- ^ which player this is
  , gFellows :: M.Map Int Member       -- ^ all the others
  , gRolls :: !Int                     -- ^ random numbers drawn so far
  } deriving (Eq, Show, Read)

-- | What each player has to themselves. The fields are those of 'Game' that
-- are named alike.
data Member = Member
  { meArea :: !Area
  , mePlayer :: !Player
  , meSwing :: Maybe (SwingDir, Float)
  , meFlow :: !Flow
  , meGuard :: !Guard
  , meCast :: Maybe Float
  , meLog :: [(Float, String)]
  , meScreen :: Screen
  , meHurt, meBlink, mePoise :: !Float
  , meMark :: Maybe Mark
  , meTown :: !Int
  , meHelping :: Maybe (Int, Float)
  , meWish :: Maybe Wish
  } deriving (Eq, Show, Read)

-- | The player whose view this is.
member :: Game -> Member
member g = Member
  { meArea = gArea g, mePlayer = gPlayer g, meSwing = gSwing g, meFlow = gFlow g, meGuard = gGuard g, meCast = gCast g, meLog = gLog g
  , meScreen = gScreen g, meHurt = gHurt g, meBlink = gBlink g, mePoise = gPoise g, meMark = gMark g, meTown = gTown g, meHelping = gHelping g, meWish = gWish g }

members :: Game -> M.Map Int Member
members g = M.insert (gSelf g) (member g) (gFellows g)

-- | What one of the players is like now. Without such a player, this one.
playerOf :: Int -> Game -> Player
playerOf k g | k == gSelf g = gPlayer g
             | otherwise = maybe (gPlayer g) mePlayer (M.lookup k (gFellows g))

-- | Every player there is, always in the same order.
party :: Game -> [Int]
party g = M.keys (M.insert (gSelf g) () (() <$ gFellows g))

-- | The same game as another player sees it, if there is such a player.
seenBy :: Int -> Game -> Game
seenBy k g
  | k == gSelf g = g
  | otherwise = case M.lookup k (gFellows g) of
      Nothing -> g
      Just m -> g
        { gSelf = k, gFellows = M.insert (gSelf g) (member g) (M.delete k (gFellows g))
        , gArea = meArea m, gPlayer = mePlayer m, gSwing = meSwing m, gFlow = meFlow m, gGuard = meGuard m, gCast = meCast m, gLog = meLog m
        , gScreen = meScreen m, gHurt = meHurt m, gBlink = meBlink m, gPoise = mePoise m, gMark = meMark m, gTown = meTown m, gHelping = meHelping m, gWish = meWish m }

-- | Do something as each of some players in turn, and then turn back.
asEach :: [Int] -> (Game -> Game) -> Game -> Game
asEach ks f g = seenBy (gSelf g) (foldl (\h k -> f (seenBy k h)) g ks)

-- | Do something as if the player were in another area. It must not be
-- anything that would move them.
asIn :: Area -> (Game -> Game) -> Game -> Game
asIn a f g | a == gArea g = f g
           | otherwise = (f g { gArea = a }) { gArea = gArea g }

-- | The other players in some area, even if they have fallen.
fellowsIn :: Area -> Game -> [Member]
fellowsIn a g = [ m | m <- M.elems (gFellows g), meArea m == a ]

-- | Those who have not fallen.
living :: Game -> [Int]
living g = [ k | (k, m) <- M.toAscList (members g), meScreen m /= Slain ]

downed :: Game -> [Int]
downed g = [ k | (k, m) <- M.toAscList (members g), meScreen m == Slain ]

livingIn :: Area -> Game -> [Int]
livingIn a g = [ k | (k, m) <- M.toAscList (members g), meScreen m /= Slain, meArea m == a ]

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
  } deriving (Eq, Show, Read)

noInput :: Input
noInput = Input 0 0 0 0 False False False False False False False False Nothing False False False False False False Nothing False Nothing

-- | One level for every ten points gained, in whichever skills, since setting
-- out; see 'newGame'.
charLevel :: Player -> Int
charLevel p = 1 + max 0 (floor ((sum (map ($ p) [plSlashing, plBludgeoning, plStabbing, plAthletics, plMysticism, plDestruction]) - 177) / 10))

isNight :: Game -> Bool
isNight = nightAt . gClock

nightAt :: Double -> Bool
nightAt t = h < 5.5 || h > 20 where h = snd (timeOfDay t) / 60

-- | Next pseudo-random number in [0,1).
roll :: Game -> (Float, Game)
roll g = (hash (gSeed g + 977) (gRolls g) 5, g { gRolls = gRolls g + 1 })

-- | A noun with "a" or "an" before it.
withArticle :: String -> String
withArticle s = (if take 1 s `elem` map pure "aeiou" then "an " else "a ") ++ s

say :: String -> Game -> Game
say s g = g { gLog = take 4 ((5, s) : gLog g) }

-- | Tell everyone in the player's area, or the whole party wherever they are.
sayHere, sayAll :: String -> Game -> Game
sayHere s g = say s g { gFellows = M.map (\m -> if meArea m == gArea g then told s m else m) (gFellows g) }
sayAll s g = say s g { gFellows = M.map (told s) (gFellows g) }

told :: String -> Member -> Member
told s m = m { meLog = take 4 ((5, s) : meLog m) }

onPlayer :: (Player -> Player) -> Game -> Game
onPlayer f g = g { gPlayer = f (gPlayer g) }

mobsHere :: Game -> [Mob]
mobsHere g = M.findWithDefault [] (gArea g) (gMobs g)

setMobs :: [Mob] -> Game -> Game
setMobs ms g = g { gMobs = M.insert (gArea g) ms (gMobs g) }

-- | Whatever flies through the area that the player is in.
shotsHere :: Game -> [Shot]
shotsHere g = [ s | s <- gShots g, shArea s == gArea g ]

-- | Forget what flies about here, as the player leaves or time passes, unless
-- others stay behind.
dropShots :: Game -> Game
dropShots g | null (fellowsIn (gArea g) g) = g { gShots = [ s | s <- gShots g, shArea s /= gArea g ] }
            | otherwise = g

-- | Raise a skill, much more slowly as it improves, and handle levelling up. A
-- hit teaches half as much at 32 as it would from nothing, and a tenth at 75.
practise :: (Player -> Float) -> (Float -> Player -> Player) -> Float -> Game -> Game
practise get set amount g
  | charLevel p' > charLevel p = say ("You have reached level " ++ show (charLevel p') ++ "!") g { gPlayer = grown }
  | otherwise = g { gPlayer = p' }
  where
    p = gPlayer g
    p' = set (min 100 (get p + amount * (1 - get p / 110) ^ (2 :: Int))) p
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

lowerThe, capital :: String -> String
lowerThe s = if "The " `isPrefixOf` s then 't' : drop 1 s else s
capital s = case s of (c : cs) -> toUpper c : cs; [] -> []

fracOf :: Float -> Float
fracOf x = x - fromIntegral (ffloor x)
