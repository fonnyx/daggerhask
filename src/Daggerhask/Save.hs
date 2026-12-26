-- | Keeping a game in a file, and reading those that older versions saved.
module Daggerhask.Save (Loaded (..), saveTo, loadFrom, readSave) where

import Control.Exception (IOException, try)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory)
import System.IO (readFile')
import System.IO.Error (isDoesNotExistError)
import Text.Read (readMaybe)

import Daggerhask.Dungeon (buildCrypt)
import Daggerhask.Game.Creatures
import Daggerhask.Game.Gear
import Daggerhask.Game.Setting
import Daggerhask.Game.State
import Daggerhask.Sprites (Look (..))
import Daggerhask.World

-- | What came of looking for a saved game.
data Loaded = Missing | Damaged | Loaded Game deriving (Eq, Show)

-- | Save a game, and say whether that worked. The file is written beside the
-- last one and then takes its place, so that the last one is still whole if
-- anything goes wrong on the way.
saveTo :: FilePath -> Game -> IO Bool
saveTo path g = either failed (const True) <$> try (createDirectoryIfMissing True (takeDirectory path) >> writeFile new (show g) >> renameFile new path)
  where
    new = path ++ ".new"
    failed :: IOException -> Bool
    failed _ = False

loadFrom :: FilePath -> IO Loaded
loadFrom path = either failed (maybe Damaged Loaded . readSave) <$> try (readFile' path)
  where failed e = if isDoesNotExistError e then Missing else Damaged

-- | Put the crypt of a game saved with another layout back as it was before
-- anyone went in, except that whatever the player went there for stays done.
-- Whoever is inside finds themselves at the way out.
relaid :: Game -> Game
relaid g
  | gLayout g == cryptLayout = g
  | otherwise = asEach (party g) (unmarked . shown) g'
  where
    spec = cryptSpec g
    crypt = buildCrypt spec
    met = maybe (gQuest g `elem` [Recovered, Rewarded]) ((/= Underway) . jbState) (gJob g)
    quarry ms = case ms of m : rest | met, hostile (mbLook m) -> m { mbHealth = 0, mbState = Dead } : rest; _ -> ms
    ((x, y, z), yaw) = lvStart crypt
    shown h | gArea h == Crypt = say "The passages are not as you remember them." (onPlayer atGate h)
            | otherwise = h
    atGate p = p { plX = x, plY = y, plZ = z, plYaw = yaw, plPitch = 0, plVelY = 0 }
    unmarked h = if fmap mkArea (gMark h) == Just Crypt then h { gMark = Nothing } else h
    g' = g { gMobs = M.insert Crypt (quarry (mobsIn spec crypt)) (gMobs g)
           , gItems = M.insert Crypt [ i | i <- itemsIn crypt, not (met && itLoot i == LootRelic) ] (gItems g)
           , gDoors = M.empty, gTraps = M.empty, gShots = [ s | s <- gShots g, shArea s /= Crypt ], gSeen = S.empty, gLayout = cryptLayout }

-- | Say what older versions had no need to, with only one player: which
-- creature is which, and where each shot is and whose.
numbered :: Game -> Game
numbered g = g { gMobs = M.mapWithKey (\a -> zipWith (number a) [0 ..]) (gMobs g), gShots = [ s { shFrom = if shMine s then gSelf g else nobody, shArea = gArea g } | s <- gShots g ] }
  where
    number a i m = m { mbId = case a of Wilds | mbLook m == LWolf -> wolfId 0 i
                                              | otherwise -> folkId (gTown g) i
                                        _ -> i }

-- | Parse a saved game, filling in fields that older versions did not have.
-- Blink was once a spell to be readied like the others.
readSave :: String -> Maybe Game
readSave s0 = relaid . (if flat then grounded else id) . (if unsplit then onPlayer split else id) . (if alone then numbered else id) <$> readMaybe (foldl upgrade (swap "plBlade = " "plSlashing = " (swap "plSpell = Blink" "plSpell = Firebolt" (if single then unseen s0 else s0)))
  [ ("gCast = ", "Nothing, ", "gLog = ")
  , ("gGuard = ", "Guard {gdUp = Nothing, gdRest = 0.0, gdJolt = 0.0}, ", "gCast = ")
  , ("gFlow = ", "Flow {flDir = Nothing, flLeft = 0.0, flQuick = False, flNext = Nothing}, ", "gGuard = ")
  , ("plWeapon = ", "IronSword, plArmour = Clothes, ", "plSlashing = ")
  , ("plPack = ", "[IronSword], ", "plArmour = ")  -- everyone set out with one
  , ("plCharms = ", "fromList [], plRings = [], plWorn = [], plDim = False, ", "plArmour = ")
  , ("plHealing = ", "0.0, ", "plWeapon = ")
  , ("plSpell = ", "Firebolt, ", "plSlashing = ")
  , ("plSight = ", "False, ", "plSlashing = ")
  , ("plBludgeoning = ", "32.0, ", "plAthletics = ")
  , ("plStabbing = ", "32.0, ", "plAthletics = ")
  , ("plMysticism = ", "28.0, ", "plDestruction = ")
  , ("shSpell = ", "Firebolt, ", "shMine = ")
  , ("shWild = ", "False, ", "shSpell = ")
  , ("gBlink = ", "0.0, ", "gQuest = ")
  , ("gMark = ", "Nothing, ", "gQuest = ")
  , ("gPoise = ", "0.0, ", "gMark = ")
  , ("mePoise = ", "0.0, ", "meMark = ")
  , ("mbCharged = ", "False, ", "mbState = ")
  , ("mbPath = ", "[], ", "mbState = ")
  , ("mbY = ", "0.0, ", "mbZ = ")
  , ("itY = ", "0.0, ", "itZ = ")
  , ("gTraps = ", "fromList [], ", "gShots = ")
  , ("gJob = ", "Nothing, gJobsDone = 0, gJobsOffered = 0, ", "gRolls = ")
  , ("gTown = ", "0, ", "gRolls = ")
  , ("gLayout = ", "0, ", "gRolls = ")
  , ("jbHome = ", "0, ", "jbGoal = ")  -- there was only Harrowmere
  , ("mbId = ", "0, mbPrey = -1, ", "mbState = ")
  , ("shFrom = ", "0, shArea = Wilds, ", "shMine = ")
  , ("gFellows = ", "fromList [], ", "gRolls = ")
  , ("gSelf = ", "0, ", "gFellows = ")
  , ("gWish = ", "Nothing, ", "gSelf = ")
  , ("gHelping = ", "Nothing, ", "gWish = ") ])
  where
    alone = not ("gFellows = " `isInfixOf` s0)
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
    -- One skill once served for every weapon. It goes to the kind in hand, and
    -- the others start afresh, so that nobody's level changes.
    unsplit = "plBlade = " `isInfixOf` s0
    split p = case damageType (plWeapon p) of
      Slashing -> p
      Bludgeoning -> p { plSlashing = plBludgeoning p, plBludgeoning = plSlashing p }
      Piercing -> p { plSlashing = plStabbing p, plStabbing = plSlashing p }
    swap old new s | old `isPrefixOf` s = new ++ swap old new (drop (length old) s)
    swap old new (c : t) = c : swap old new t
    swap _ _ [] = []
    -- If a field is missing, put it and its value in front of the next field,
    -- everywhere that one appears.
    upgrade s (field, value, next)
      | field `isInfixOf` s = s
      | otherwise = insert s
      where
        insert t | next `isPrefixOf` t = field ++ value ++ next ++ insert (drop (length next) t)
        insert (c : t) = c : insert t
        insert [] = []
