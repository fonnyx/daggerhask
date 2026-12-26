-- | Where a game is set: its levels, which crypt it needs, who and what is
-- there to begin with, and what places are called.
module Daggerhask.Game.Setting
  ( buildWorld, worldWith, worldFor, newGame, newPlayer, join, setAside, bringBack, keepable, mobsIn, itemsIn, cryptLayout, peopled, placeName, whereabouts
  , neighbours, cryptSpec, themeAt, openSite, cryptName, airOf, menace, grit, nearVillage, here
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Dungeon (CryptSpec (..), Goal (..), buildCrypt)
import Daggerhask.Game.Creatures
import Daggerhask.Game.State
import Daggerhask.Interior (Room (..), buildIndoors, roomAt)
import Daggerhask.Noise (hash)
import Daggerhask.Overworld (buildWilds)
import Daggerhask.Province
import Daggerhask.Sprites (Weapon (..))
import Daggerhask.Texture (Theme (..))
import Daggerhask.World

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

newGame :: World -> Int -> Game
newGame world seed = Game
  { gSeed = seed, gArea = Wilds
  , gPlayer = newPlayer (lvStart (wWilds world))
  , gMobs = M.fromList [ (a, mobsIn (wSpec world) (level world a)) | a <- areas ]
  , gItems = M.fromList [ (a, itemsIn (level world a)) | a <- areas ]
  , gDoors = M.empty, gTraps = M.empty, gShots = [], gSwing = Nothing, gFlow = noFlow, gGuard = Guard Nothing 0 0
  , gCast = Nothing, gLog = [], gScreen = Title, gClock = 9 * 60, gHurt = 0, gBlink = 0, gPoise = 0, gMark = Nothing, gQuest = Unasked, gSeen = S.empty
  , gJob = Nothing, gJobsDone = 0, gJobsOffered = 0, gTown = 0, gLayout = cryptLayout, gRolls = 0
  , gHelping = Nothing, gWish = Nothing, gSelf = 0, gFellows = M.empty
  }
  where areas = [minBound .. maxBound]

-- | Someone just setting out, from a place and facing some way.
newPlayer :: (Place, Float) -> Player
newPlayer ((x, y, z), yaw) = Player
  { plX = x, plY = y, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0, plBob = 0
  , plHealth = 50, plMaxHealth = 50, plFatigue = 100, plMaxFatigue = 100, plMagicka = 40, plMaxMagicka = 40
  , plGold = 20, plPotions = 1, plHealing = 0, plWeapon = IronSword, plPack = [IronSword], plCharms = M.empty, plRings = [], plWorn = [], plDim = False, plArmour = Clothes, plSpell = Firebolt, plSight = False
  , plSlashing = 32, plBludgeoning = 32, plStabbing = 32, plAthletics = 25, plMysticism = 28, plDestruction = 28 }

-- | Let someone join the party, where the player is standing. Whoever has
-- that number already stays as they are.
join :: Int -> Player -> Game -> Game
join k p g
  | k `elem` party g = g
  | otherwise = g { gFellows = M.insert k new (gFellows g) }
  where
    at = gPlayer g
    new = Member
      { meArea = gArea g, mePlayer = p { plX = plX at, plY = plY at, plZ = plZ at, plYaw = plYaw at, plPitch = 0, plVelY = 0 }
      , meSwing = Nothing, meFlow = noFlow, meGuard = Guard Nothing 0 0, meCast = Nothing, meLog = [], meScreen = Playing
      , meHurt = 0, meBlink = 0, mePoise = 0, meMark = Nothing, meTown = gTown g, meHelping = Nothing, meWish = Nothing }

-- | The game without whoever else is in it, for as long as they are away, and
-- what they were like.
setAside :: Game -> (Maybe Member, Game)
setAside g = (snd <$> M.lookupMin (gFellows g), g { gFellows = M.empty, gWish = Nothing, gHelping = Nothing })

-- | Let a friend in, or back in. They turn up where the player is, for much may
-- have changed since they left. Somebody new is as able as the player, or they
-- would be of little help in the middle of a game.
bringBack :: Maybe Member -> Game -> Game
bringBack away g
  | not (M.null (gFellows g)) = g
  | otherwise = begun (seenBy (gSelf g) (begun (seenBy k (join k (maybe new mePlayer away) g))))
  where
    k = if gSelf g == 0 then 1 else 0
    p = gPlayer g
    new = p { plHealth = plMaxHealth p, plFatigue = plMaxFatigue p, plMagicka = plMaxMagicka p, plHealing = 0, plSight = False }
    begun h | gSelf h == k = h { gScreen = if fmap meScreen away == Just Slain then Slain else Playing, gMark = away >>= meMark >>= lasting, gPlayer = (gPlayer h) { plHealing = 0 } }
            | otherwise = h { gScreen = if gScreen h == Title then Playing else gScreen h }
    -- The last crypt that they knew may be another one by now.
    lasting m = if mkArea m == Crypt then Nothing else Just m

-- | The game as it should be kept, with nobody in the middle of a menu. Those who have
-- fallen stay down.
keepable :: Game -> Game
keepable g = asEach (party g) up g { gWish = Nothing, gFellows = M.map (\m -> m { meWish = Nothing }) (gFellows g) }
  where up h = if gScreen h == Slain then h else h { gScreen = Playing }

-- | A level's creatures and loot as they are before anyone disturbs them.
mobsIn :: CryptSpec -> Level -> [Mob]
mobsIn (CryptSpec _ tier goal _) lv =
  [ Mob l x y z (health i l) (hash 3 i 0) 0 False [] i nobody Calm | (i, (l, (x, y, z))) <- zip [0 ..] (lvSpawns lv) ]
  where
    health i l | Slay _ <- goal, i == 0 = 40 + 14 * fromIntegral tier
               | hostile l && lvArea lv == Crypt = crHealth (creature l) * (1 + 0.12 * fromIntegral tier)
               | otherwise = crHealth (creature l)

itemsIn :: Level -> [Item]
itemsIn lv = [ Item l x y z | (l, (x, y, z)) <- lvLoot lv ]

-- | Changes whenever the same seed starts to give a different crypt, which is
-- when what a saved game says about its crypt no longer fits.
cryptLayout :: Int
cryptLayout = 4

-- | Fill the room the player is in with whoever is there at this hour. Those
-- in rooms that others of the party are in stay there.
peopled :: Game -> Game
peopled g = case roomAt (plX (gPlayer g)) (plZ (gPlayer g)) of
  Just r | gArea g == Indoors -> setMobs ([ Mob l x (rmFloor r x z) z (crHealth (creature l)) 0 0 False [] (inRoom r i) nobody Calm | (i, (l, x, z)) <- zip [0 ..] (rmFolk r (gClock g)) ] ++ elsewhere r) g
  _ -> g
  where
    elsewhere r = [ m | let others = [ q | f <- fellowsIn Indoors g, Just q <- [placed (plX (mePlayer f)) (plZ (mePlayer f))], q /= rmInside r ], not (null others)
                      , m <- mobsHere g, Just q <- [placed (mbX m) (mbZ m)], q `elem` others ]
    placed x z = rmInside <$> roomAt x z
    -- Numbered by where the door is on the surface, which no two rooms share.
    inRoom r i = let (x, z, _) = rmOutside r in (round (2 * x) * 100000 + round (2 * z)) * 100 + i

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

-- | What strikes whoever goes into a crypt.
airOf :: Theme -> String
airOf t = case t of
  Veldrane -> "The air turns cold and stale."
  Ossuary -> "Bones are stacked to the ceiling. The air is dry and old."
  Rootbound -> "Roots have broken in. It smells of earth and rot."
  Barrow -> "Dust hangs over the old kings' stones."
  Drowned -> "Water drips in the dark, and slime coats the walls."
  Mine -> "Cold comes off the bare rock. Something glitters in it."

-- | How much harder monsters hit in tougher crypts, and when there are more
-- people for them to deal with.
menace :: Game -> Float
menace g = (if gArea g == Crypt then 1 + 0.07 * fromIntegral (csTier (cryptSpec g)) else 1) * (1 + furyEach * company g)

-- | How many others are up and about in the player's area.
company :: Game -> Float
company g = fromIntegral (max 0 (length (livingIn (gArea g) g) - 1))

-- | How many times their usual strength it takes to bring down monsters here,
-- which hold out longer against more people. Those who have fallen do not count.
grit :: Game -> Float
grit g = 1 + gritEach * company g

-- | How much each player after the first adds to the strength that monsters
-- have, and to that of their blows.
gritEach, furyEach :: Float
gritEach = 1
furyEach = 0.5

-- | Too close to any settlement for beasts.
nearVillage :: Float -> Float -> Bool
nearVillage x z = let (t, d) = townNear x z in d < townRadius (tnKind t) + 11

-- | The settlement the player is in, or the nearest one.
here :: Game -> Town
here g = fst (townNear (plX p) (plZ p)) where p = gPlayer g
