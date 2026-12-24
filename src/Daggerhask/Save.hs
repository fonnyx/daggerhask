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
import Daggerhask.Game.Setting
import Daggerhask.Game.State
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
