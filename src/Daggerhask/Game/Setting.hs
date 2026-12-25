-- | Where a game is set: its levels, which crypt it needs, who and what is
-- there to begin with, and what places are called.
module Daggerhask.Game.Setting
  ( buildWorld, worldWith, worldFor, newGame, mobsIn, itemsIn, cryptLayout, peopled, placeName, whereabouts
  , neighbours, cryptSpec, themeAt, openSite, cryptName, airOf, menace, nearVillage, here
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
  , gPlayer = Player { plX = x, plY = y, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0, plBob = 0
                     , plHealth = 50, plMaxHealth = 50, plFatigue = 100, plMaxFatigue = 100, plMagicka = 40, plMaxMagicka = 40
                     , plGold = 20, plPotions = 1, plHealing = 0, plWeapon = IronSword, plPack = [IronSword], plCharms = M.empty, plRings = [], plWorn = [], plDim = False, plArmour = Clothes, plSpell = Firebolt, plSight = False
                     , plSlashing = 32, plBludgeoning = 32, plStabbing = 32, plAthletics = 25, plMysticism = 28, plDestruction = 28 }
  , gMobs = M.fromList [ (a, mobsIn (wSpec world) (level world a)) | a <- areas ]
  , gItems = M.fromList [ (a, itemsIn (level world a)) | a <- areas ]
  , gDoors = M.empty, gTraps = M.empty, gShots = [], gSwing = Nothing, gFlow = noFlow, gGuard = Guard Nothing 0 0
  , gCast = Nothing, gLog = [], gScreen = Title, gClock = 9 * 60, gHurt = 0, gBlink = 0, gPoise = 0, gMark = Nothing, gQuest = Unasked, gSeen = S.empty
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
               | hostile l && lvArea lv == Crypt = crHealth (creature l) * (1 + 0.12 * fromIntegral tier)
               | otherwise = crHealth (creature l)

itemsIn :: Level -> [Item]
itemsIn lv = [ Item l x y z | (l, (x, y, z)) <- lvLoot lv ]

-- | Changes whenever the same seed starts to give a different crypt, which is
-- when what a saved game says about its crypt no longer fits.
cryptLayout :: Int
cryptLayout = 4

-- | Fill the room the player is in with whoever is there at this hour.
peopled :: Game -> Game
peopled g = case roomAt (plX (gPlayer g)) (plZ (gPlayer g)) of
  Just r | gArea g == Indoors -> setMobs [ Mob l x (rmFloor r x z) z (crHealth (creature l)) 0 0 False [] Calm | (l, x, z) <- rmFolk r (gClock g) ] g
  _ -> g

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

-- | How much harder monsters hit in tougher crypts.
menace :: Game -> Float
menace g = if gArea g == Crypt then 1 + 0.07 * fromIntegral (csTier (cryptSpec g)) else 1

-- | Too close to any settlement for beasts.
nearVillage :: Float -> Float -> Bool
nearVillage x z = let (t, d) = townNear x z in d < townRadius (tnKind t) + 11

-- | The settlement the player is in, or the nearest one.
here :: Game -> Town
here g = fst (townNear (plX p) (plZ p)) where p = gPlayer g
