-- | Checks on generation and rules, plus a bot that plays the whole quest
-- through the same 'step' function the game uses.
module Main (main) where

import Control.Monad (unless)
import Data.List (minimumBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import System.Exit (exitFailure)

import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Sprites (Look (..), SwingDir (..))
import Daggerhask.World

main :: IO ()
main = do
  results <- mapM run
    [ ("crypts: every cell can be walked to (60 seeds)", null [ s | s <- [1 .. 60], not (connected (plan s)) ])
    , ("crypts: the lich is far from the entrance", null [ s | s <- [1 .. 60], bossDistance (plan s) < 15 ])
    , ("levels: starts, spawns and loot are in the open", null (concatMap (misplaced . buildWorld) [seed, 1, 2, 3]))
    , ("fuzz: random play never enters a wall or falls through", all fuzz [1 .. 8])
    , ("combat: a swung sword kills a rat", swordKills)
    , ("combat: monsters can kill the player", monstersKill)
    , ("combat: a firebolt hurts what it hits", boltHurts)
    , ("magicka: refills quickly in safety, slowly when hunted", magickaWorks)
    , ("casting: the hand appears, then goes away", castShows)
    , ("saves: games saved before the casting hand still load", oldSaveLoads)
    , ("saves: reading a shown game gives it back", all (\g -> readSave (show g) == Just g) [start, questDone])
    , ("services: resting takes gold, heals and advances to morning", restWorks)
    , ("quest: a bot can finish it (crypt seeds " ++ show questSeeds ++ ")", all (\s -> gQuest (playQuest s) == Rewarded) questSeeds)
    ]
  unless (and results) exitFailure
  where run (name, ok) = putStrLn ((if ok then "ok    " else "FAIL  ") ++ name) >> pure ok

seed :: Int
seed = 11

questSeeds :: [Int]
questSeeds = [11, 1, 2]

world :: World
world = buildWorld seed

start :: Game
start = (newGame world seed) { gScreen = Playing }

connected :: Plan -> Bool
connected p = M.size (reachable (plCells p) (plStart p)) == M.size (plCells p)

bossDistance :: Plan -> Int
bossDistance p = M.findWithDefault 0 (plBoss p) (reachable (plCells p) (plStart p))

misplaced :: World -> [String]
misplaced w = concat
  [ [ show (lvArea lv) ++ " " ++ what | (what, x, z) <- points, lvSolid lv x z ]
  | a <- [Wilds, Crypt], let lv = level w a, let (sx, sz, _) = lvStart lv
  , let points = ("start", sx, sz) : [ (show l, x, z) | (l, x, z) <- lvSpawns lv ] ++ [ (show l, x, z) | (l, x, z) <- lvLoot lv ] ]

fuzz :: Int -> Bool
fuzz n = go (1500 :: Int) (if even n then start else inCrypt world start)
  where
    go 0 _ = True
    go k g = fine g && go (k - 1) (immortal (step world 0.04 (inputs k) g))
    fine g = let p = gPlayer g; lv = level world (gArea g)
             in not (lvSolid lv (plX p) (plZ p)) && plY p >= lvFloor lv (plX p) (plZ p) - 0.7
    inputs k = let r i = hash n (k `div` 12) i in noInput
      { inForward = if r 1 < 0.8 then 1 else -1, inStrafe = r 2 * 2 - 1, inTurn = (r 3 - 0.5) * 0.2, inRun = r 4 < 0.5
      , inJump = r 5 < 0.2, inUse = hash n k 6 < 0.1, inCast = hash n k 7 < 0.05, inSwing = if r 8 < 0.3 then Just SwingLeft else Nothing }

immortal :: Game -> Game
immortal g = g { gPlayer = (gPlayer g) { plHealth = plMaxHealth (gPlayer g) } }

inCrypt :: World -> Game -> Game
inCrypt w g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = lvFloor (wCrypt w) x z, plYaw = yaw } }
  where (x, z, yaw) = lvStart (wCrypt w)

-- | The first crypt room with a single monster in front of the player.
facing :: Look -> Float -> Game
facing l d = g { gMobs = M.insert Crypt [Mob l (plX p) (plZ p + d) 9 0 0 Calm] (gMobs g) }
  where g = inCrypt world start; p = gPlayer g

swordKills, monstersKill, boltHurts, magickaWorks, castShows, oldSaveLoads, restWorks :: Bool
swordKills = any ((== [Dead]) . map mbState . cryptMobs) (take 600 (iterate (immortal . step world 0.05 noInput { inSwing = Just SwingDown }) (facing LRat 1.5)))
monstersKill = any ((== Slain) . gScreen) (take 2000 (iterate (step world 0.05 noInput) (facing LGhoul 2)))
boltHurts = any (any ((< 9) . mbHealth) . cryptMobs) (take 40 (iterate (step world 0.05 noInput) (step world 0.05 noInput { inCast = True } (facing LSkeleton 3))))
magickaWorks = refill [] > 38 && refill [Dead] > 38 && refill [Hunting] < 6
  where
    -- Magicka regained from empty in ten seconds beside a ghoul in some state.
    refill states =
      let g = facing LGhoul 4
          mobs = [ m { mbState = st } | st <- states, m <- cryptMobs g ]
          drained = g { gMobs = M.insert Crypt mobs (gMobs g), gPlayer = (gPlayer g) { plMagicka = 0 } }
      in plMagicka (gPlayer (iterate (immortal . step world 0.05 noInput) drained !! 200))
castShows = map (maybe False (const True) . gCast) [start, cast, iterate (step world 0.05 noInput) cast !! 5, iterate (step world 0.05 noInput) cast !! 11] == [False, True, True, False]
  where cast = step world 0.05 noInput { inCast = True } start
oldSaveLoads = readSave (strip (show start)) == Just start && length (strip (show start)) < length (show start)
  where
    field = "gCast = Nothing, "
    strip t | take (length field) t == field = drop (length field) t
    strip (c : t) = c : strip t
    strip [] = []
restWorks = plGold p == 12 && plHealth p == plMaxHealth p && gClock g == 1440 + 420
  where
    g = step world 0.01 noInput { inChoice = Just 1 } hurt { gScreen = Talk "" "" (Just Tavern) }
    hurt = start { gPlayer = (gPlayer start) { plHealth = 5 } }
    p = gPlayer g

cryptMobs :: Game -> [Mob]
cryptMobs = M.findWithDefault [] Crypt . gMobs

-- The bot -------------------------------------------------------------------

questDone :: Game
questDone = playQuest seed

playQuest :: Int -> Game
playQuest s = use elder (backOut (fetch (use gate (use elder begin))))
  where
    w = buildWorld s
    begin = (newGame w s) { gScreen = Playing }
    pl = plan s
    elder = (259, 252)
    gate = case [ q | q <- lvPortals (wWilds w), ptService q == EnterCrypt ] of (q : _) -> (ptX q, ptZ q); [] -> (0, 0)

    -- Walk straight at a point on the surface, then press use until it reacts.
    use target g0 = go (4000 :: Int) g0
      where
        done g = gArea g /= gArea g0 || gScreen g /= Playing
        go n g | done g = g { gScreen = if gScreen g == Slain then Slain else Playing }
               | n == 0 = g
               | near target g < 1.8 = go (n - 1) (act noInput { inUse = True, inTurn = bearing target g } g)
               | otherwise = go (n - 1) (act (toward (lane g) g) g)
        -- Keep to the middle of the main road until level with the target.
        lane g = let (tx, tz) = target; p = gPlayer g in if abs (plZ p - tz) > 4 then (256, plZ p + signum (tz - plZ p) * 3) else (tx, tz)

    act i = immortal . step w 0.04 i
    near (x, z) g = let p = gPlayer g in sqrt ((plX p - x) ^ (2 :: Int) + (plZ p - z) ^ (2 :: Int)) :: Float
    bearing (x, z) g = let p = gPlayer g in atan2 (x - plX p) (z - plZ p) - plYaw p
    toward t g = noInput { inTurn = bearing t g, inForward = 1 }

    fetch = follow (plBoss pl) (\g -> gQuest g == Recovered)
    backOut g = use exitGate (follow (cellOf (inCrypt w g)) (\h -> near exitGate h < 2) g)
    exitGate = case lvPortals (wCrypt w) of (q : _) -> (ptX q, ptZ q); [] -> (0, 0)
    cellOf g = let p = gPlayer g in (ffloor (plX p / cellSize), ffloor (plZ p / cellSize))
    centre (x, z) = ((fromIntegral x + 0.5) * cellSize, (fromIntegral z + 0.5) * cellSize)

    -- Descend the walking-distance field to a cell, opening doors on the way
    -- and cutting down anything that gets close.
    follow goal done = go (12000 :: Int)
      where
        field = reachable (plCells pl) goal
        go n g | n == 0 || done g = g
               | otherwise = go (n - 1) (act (choose g) g)
        choose g
          | (m : _) <- foes g = noInput { inTurn = bearing (mbX m, mbZ m) g, inSwing = Just SwingUp }
          | c == goal = let (x, z) = centre goal in toward (if near (x, z) g < 0.3 || gQuest g == Recovered then (x + 0.9, z + 0.9) else (x, z)) g
          | shut = noInput { inTurn = bearing (centre next) g, inUse = not opening }
          | otherwise = toward (centre next) g
          where
            c@(cx, cz) = cellOf g
            next = minimumBy (comparing (\q -> M.findWithDefault maxBound q field)) [(cx + 1, cz), (cx - 1, cz), (cx, cz + 1), (cx, cz - 1)]
            doorsNear = [ i | (i, d) <- zip [0 ..] (foldr (:) [] (lvDoors (wCrypt w))), cellAt d `elem` [c, next], near (dX d, dZ d) g < 2.2, doorOpenness g i < 0.7 ]
            cellAt d = (ffloor (dX d / cellSize), ffloor (dZ d / cellSize))
            shut = not (null doorsNear)
            opening = or [ True | i <- doorsNear, Just (DoorState _ True) <- [M.lookup i (gDoors g)] ]
    foes g = [ m | m <- cryptMobs g, mbState m `notElem` [Dead, Calm], near (mbX m, mbZ m) g < 2.3 ]
