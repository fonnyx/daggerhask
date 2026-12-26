-- | Pairs of bots who play over a pretend line, for seeing what lag does to the
-- game: how far what they see is from what really happens, whether fights get
-- harder, and how long it takes to put things right.
module Lag (lag) where

import Control.Exception (evaluate)
import qualified Data.IntMap.Strict as IM
import Data.List (sort)
import qualified Data.Map.Strict as M
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)

import Bot
import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Pace (held, stepTime)
import Daggerhask.Rollback
import Daggerhask.World
import Team
import Wire

-- | What a player was shown before some step, or what was really there: their own
-- place and health, their friend's place, and the monsters.
data Sight = Sight { siMe :: !Place, siHealth :: !Float, siFriend :: !Place, siMobs :: !(M.Map Int (Place, Float)) }

sight :: Game -> Sight
sight g = Sight (playerAt p) (plHealth p) (case [ playerAt (gPlayer (seenBy k g)) | k <- party g, k /= gSelf g ] of q : _ -> q; [] -> playerAt p)
  (M.fromList [ (mbId m, (mobAt m, mbHealth m)) | m <- mobs g, mbState m /= Dead, distance p (mobAt m) < 14 ])
  where p = gPlayer g

-- | A bot, the game when it last thought, what it did then, and all that it was shown.
data Brain = Brain !Mind (Maybe Game) !Input !(IM.IntMap Sight)

data Outing = Outing
  { ouSteps, ouReplayed, ouWaits :: !Int
  , ouParted :: !Bool
  , ouLost :: !Float                       -- ^ health, in full bars for each
  , ouFalls, ouKills :: !Int
  , ouMe, ouHealth, ouFriend, ouMobs :: [Float]  -- ^ how far off each thing was that they saw
  }

-- | How long an outing lasts at most, in steps.
longest :: Int
longest = 120 * 60

outing :: Line -> [Bot] -> Int -> Outing
outing line bots seed = Outing
  { ouSteps = sum [ played (sdPeer s) | s <- ends ], ouReplayed = sum [ replayed (sdPeer s) | s <- ends ], ouWaits = sum (map sdWaits ends)
  , ouParted = or [ partedAt (sdPeer s) /= Nothing || checksum g /= checksum (truth IM.! n) | s <- ends, let (n, g) = settled (sdPeer s) ]
  , ouLost = sum [ max 0 (plHealth p - plHealth q) / plMaxHealth p | (g, h) <- pairs, k <- [0, 1], let p = gPlayer (seenBy k g), let q = gPlayer (seenBy k h) ] / 2
  , ouFalls = length [ () | (g, h) <- pairs, k <- [0, 1], k `elem` living g, k `notElem` living h ]
  , ouKills = length [ () | (g, h) <- pairs, (m, m') <- zip (mobs g) (mobs h), mbState m /= Dead, mbState m' == Dead ]
  , ouMe = [ apart (siMe a) (siMe b) | (a, b) <- compared ], ouHealth = [ abs (siHealth a - siHealth b) | (a, b) <- compared ], ouFriend = [ apart (siFriend a) (siFriend b) | (a, b) <- compared ]
  , ouMobs = [ apart x y | (a, b) <- compared, ((x, _), (y, _)) <- M.elems (M.intersectionWith (,) (siMobs a) (siMobs b)) ] }
  where
    (w0, g0) = atGate bots seed
    pl = cryptPlan (wSpec w0)
    talk = converse line (\_ _ -> True) act (\k -> Brain (freshMind (seed * 100 + k)) Nothing noInput IM.empty) (0, 1) w0 g0
    end = head' [ t | (n, t) <- zip [0 :: Int ..] talk, n `mod` 30 == 0, n >= longest || n > 0 && over t ]
    over t = let (_, g) = present (sdPeer (fst (tkSides t))) in null (living g) || and [ gArea (seenBy k g) /= Crypt | k <- living g ]
    ends = let (a, b) = tkSides end in [a, b]
    last' = minimum [ fst (settled (sdPeer s)) | s <- ends ]
    until' = maximum [ fst (settled (sdPeer s)) | s <- ends ]
    -- What really happened, once everything is known.
    truth = IM.fromDistinctAscList (zip [0 .. until'] (go 0 w0 g0))
      where go n w g = g : (let h = stepAll w stepTime (M.fromList [ (k, IM.findWithDefault noInput n (sdDid s)) | (k, s) <- zip [0 ..] ends ]) g in checkless h `seq` go (n + 1) (worldFor w h) h)
    checkless g = gPlayer g `seq` length (concat (M.elems (gMobs g)))
    pairs = [ (truth IM.! n, truth IM.! (n + 1)) | n <- [0 .. last' - 1] ]
    compared = [ (a, sight (seenBy k (truth IM.! n))) | (k, s) <- zip [0 ..] ends, let Brain _ _ _ saw = sdMind s, (n, a) <- IM.toList saw, n <= last' ]

    -- They think thirty times a second, and hold what they hold in between.
    act k n (Brain mind before inp saw) w g
      | gArea g /= Crypt || gScreen g == Slain = (Brain mind before noInput saw', noInput)
      | odd n = (Brain mind before (held inp) saw', held inp)
      | otherwise = let m0 = maybe mind (\old -> rnMind (noted mind g (Run old mind noTally))) before
                        (m, i) = partake (bots !! k) w pl inside m0 { miHome = miHome m0 || length inside < length (living g) } g
                    in m `seq` (Brain m (Just g) i saw', i)
      where saw' = if n `mod` 3 == 0 then IM.insert n (sight g) saw else saw
            inside = [ j | j <- living g, gArea (seenBy j g) == Crypt ]

apart :: Place -> Place -> Float
apart (a, b, c) (x, y, z) = sqrt ((a - x) ^ (2 :: Int) + (b - y) ^ (2 :: Int) + (c - z) ^ (2 :: Int))

head' :: [a] -> a
head' xs = case xs of x : _ -> x; [] -> error "lag: nothing there"

lag :: ([IO [Outing]] -> IO [[Outing]]) -> (String -> [String] -> [[String]] -> IO ()) -> Int -> IO ()
lag spread table seeds = do
  let lines' = [ ("none", perfect), ("50 ms", Line 25 5 0.01 0 (0, 0) 1), ("100 ms", Line 50 10 0.01 0 (0, 0) 1), ("200 ms", Line 100 20 0.01 0 (0, 0) 1), ("300 ms", Line 150 20 0.02 0 (0, 0) 1), ("100 ms, bad", Line 40 60 0.15 0.05 (0, 0) 1) ]
      teams = [ ([Bot b t True, Bot c t True], s) | s <- [1 .. seeds], (b, c) <- [(Swords, Mage), (Maces, AllRound)], t <- [minBound .. maxBound] ]
  done <- spread [ do let o = outing line bots s
                      _ <- evaluate (ouLost o + sum (ouMe o) + sum (ouHealth o) + sum (ouFriend o) + sum (ouMobs o) + (if ouParted o then 1 else 0))
                      pure [o]
                 | (_, line) <- lines', (bots, s) <- teams ]
  let per = length teams
      dp n x = showFFloat (Just n) (x :: Float) ""
      mean xs = if null xs then 0 else sum xs / fromIntegral (length xs) :: Float
      -- What only one in so many is more than.
      rare :: Int -> [Float] -> Float
      rare n xs = case drop (length xs - 1 - length xs `div` n) (sort xs) of x : _ -> x; [] -> 0
      share xs = let n = length (filter (> 0.5) xs) in dp 2 (100 * fromIntegral n / fromIntegral (max 1 (length xs))) ++ "%"
  table "Pairs of bots over a line" ["There and back", "Outings", "Differences", "Steps replayed for each played", "Waits a minute", "Friend off by (m), 1 in 100", "At worst", "Monsters off by (m), 1 in 1,000", "At worst", "Self off by (m), at worst", "Own health wrong", "Bars lost each", "Falls", "Kills"]
    [ [ name, show per, show (length (filter ouParted os)), dp 2 (total ouReplayed / total ouSteps), dp 1 (total ouWaits / (total ouSteps / 3600)), dp 2 (rare 100 friends), dp 2 (rare 1000000 friends), dp 2 (rare 1000 foes), dp 2 (rare 1000000 foes), dp 2 (rare 1000000 (concatMap ouMe os))
      , share (concatMap ouHealth os), dp 2 (mean (map ouLost os)), dp 0 (total ouFalls), dp 0 (total ouKills) ]
    | (i, (name, _)) <- zip [0 ..] lines', let os = concat (take per (drop (i * per) done)), let friends = concatMap ouFriend os, let foes = concatMap ouMobs os, let total f = fromIntegral (sum (map f os)) ]
  timing

-- | How long a peer takes over each step, among other things to go back and put
-- right what it guessed, when the friend changes their mind all the time.
timing :: IO ()
timing = do
  let bots = [Bot Swords Expert True, Bot Mage Expert True]
      (w, g) = atGate bots 1
      input k n = noInput { inForward = 1, inTurn = if (n + 7 * k) `mod` 40 < 20 then 0.04 else -0.04, inStrafe = if (n `div` 5 + k) `mod` 2 == 0 then 1 else -1, inSwing = if n `mod` 45 == 9 * k then Just (toEnum 0) else Nothing }
      go :: Int -> Int -> Peer -> [Double] -> IO [Double]
      go _ 1800 _ ts = pure ts
      go late n p ts = do
        t0 <- getMonotonicTime
        let news = [ Packet from [ input 1 i | i <- [from .. n - late] ] (max 0 (n - late)) (n - late + 1) (fromIntegral late) [] | n > late, let from = max 0 (n - late - 3) ]
            p' = snd (play (input 0 n) (receive news p))
        _ <- evaluate p'
        t1 <- getMonotonicTime
        go late (n + 1) p' ((t1 - t0) * 1000 : ts)
  putStrLn "\n### Milliseconds a step takes, of the 16.7 there are\n"
  mapM_ (\late -> do
    ts <- sort <$> go late 0 (linked 0 w g) []
    let at q = showFFloat (Just 2) (ts !! min (length ts - 1) (floor (q * fromIntegral (length ts) :: Double))) ""
    putStrLn ("- a friend " ++ show late ++ " steps behind: usually " ++ at 0.5 ++ ", 1 in 100 over " ++ at 0.99 ++ ", at worst " ++ at 1)) [0, 3, 6, 12, 28]
