-- | Judges how hard the game is, by having bots that can die play it. See the
-- README for how to run this, and "Bot" for how they play.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM_, unless)
import Data.IORef
import Data.List (intercalate, sortOn)
import qualified Data.Map.Strict as M
import Numeric (showFFloat)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO

import Bot
import Career
import Lag
import Team
import Daggerhask.Game
import Daggerhask.Sprites (Look (..), Material (..), Weapon (..), weaponMake)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["careers", seeds, jobs, file] -> careers False (read seeds) (read jobs) file >>= report (read jobs)
    ["thrifty", seeds, jobs, file] -> careers True (read seeds) (read jobs) file >>= report (read jobs)
    ["report", jobs, file] -> readFile file >>= report (read jobs) . map read . lines
    ["duels", n] -> duels (read n)
    ["teams", seeds, jobs, file] -> teams (read seeds) (read jobs) file >>= compareTeams
    ["lag", seeds] -> lag spread table (read seeds)
    ["compare", file] -> readFile file >>= compareTeams . map read . lines
    [] -> careers False 2 8 "/dev/null" >>= report 8
    _ -> die "usage: balance [careers SEEDS JOBS FILE | thrifty SEEDS JOBS FILE | report JOBS FILE | duels N | teams SEEDS JOBS FILE | compare FILE | lag SEEDS]"

-- | Work through some tasks on every core, and give the results in order.
spread :: [IO a] -> IO [a]
spread tasks = do
  n <- getNumCapabilities
  boxes <- mapM (const newEmptyMVar) tasks
  todo <- newIORef (zip tasks boxes)
  let go = atomicModifyIORef' todo (\ts -> (drop 1 ts, take 1 ts)) >>= mapM_ (\(t, box) -> t >>= putMVar box >> go)
  replicateM_ n (forkIO go)
  mapM takeMVar boxes

-- | What is kept of an attempt.
data Row = Row
  { rBuild :: Build, rTalent :: Talent, rSeed, rJob, rTry, rTier :: Int, rGoal, rTheme :: String, rOutcome :: Outcome, rKiller :: String
  , rLevel, rLevelAfter, rGold, rGoldAfter, rPotions, rTrips, rKills, rWedged :: Int
  , rSeconds, rHealth :: Float, rWeapon :: Weapon, rArmour :: Armour, rHurt :: [(String, Float)]
  , rSpent :: [(String, Int)], rCharm :: String  -- ^ gold spent on magic beforehand, and the enchantment in use, if any
  , rRings :: [Ring], rSaved :: Bool  -- ^ rings worn, and whether Last Breath went dark
  , rSkills :: [Float]  -- ^ slashing, bludgeoning, stabbing, athletics, mysticism, destruction
  } deriving (Show, Read)

row :: Attempt -> Row
row a = Row
  { rBuild = btBuild (atBot a), rTalent = btTalent (atBot a), rSeed = atSeed a, rJob = atJob a, rTry = atTry a, rTier = atTier a, rGoal = atGoal a, rTheme = show (atTheme a)
  , rOutcome = atOutcome a, rKiller = if atOutcome a == Died then taLast t else "", rLevel = atLevel a, rLevelAfter = charLevel p, rGold = atGold a, rGoldAfter = plGold p
  , rPotions = taPotions t, rTrips = atTrips a, rKills = sum (taKills t), rWedged = taWedged t, rSeconds = taSeconds t, rHealth = plMaxHealth p, rWeapon = plWeapon p, rArmour = plArmour p
  , rHurt = M.toList (taHurt t), rSpent = M.toList (atSpent a), rCharm = concat (take 1 [ enchantName (chKind c) | c <- M.elems (plCharms p) ]), rRings = plWorn p, rSaved = plDim p, rSkills = map ($ p) [plSlashing, plBludgeoning, plStabbing, plAthletics, plMysticism, plDestruction] }
  where t = atTally a; p = gPlayer (atGame a)

careers :: Bool -> Int -> Int -> FilePath -> IO [Row]
careers thrifty seeds jobs file = do
  done <- newMVar (0 :: Int)
  h <- openFile file WriteMode
  hSetBuffering h LineBuffering
  -- The seeds go outermost, so that a run cut short has a fair mix.
  let bots = [ (Bot b t thrifty, s) | s <- [1 .. seeds], t <- [minBound .. maxBound], b <- [minBound .. maxBound] ]
  rows <- spread [ do let rs = map row (career bot s jobs)
                          text = unlines (map show rs)
                      _ <- evaluate (length text)
                      modifyMVar_ done (\n -> hPutStr h text >> hPutStr stderr ("\r" ++ show (n + 1) ++ " of " ++ show (length bots) ++ " careers") >> pure (n + 1))
                      pure rs
                 | (bot, s) <- bots ]
  hPutStrLn stderr ""
  hClose h
  pure (concat rows)

-- Reporting -------------------------------------------------------------------------

table :: String -> [String] -> [[String]] -> IO ()
table title heads rows = unless (null rows) $ do
  putStrLn ("\n### " ++ title ++ "\n")
  putStrLn (line heads)
  putStrLn (line ("---" : map (const "---:") (drop 1 heads)))
  mapM_ (putStrLn . line) rows
  where line cells = "| " ++ intercalate " | " cells ++ " |"

mean :: [Float] -> Float
mean [] = 0
mean xs = sum xs / fromIntegral (length xs)

middleOf :: Ord a => [a] -> Maybe a
middleOf [] = Nothing
middleOf xs = Just (sortOn id xs !! (length xs `div` 2))

dp :: Int -> Float -> String
dp n x = showFFloat (Just n) x ""

percent :: Int -> Int -> String
percent _ 0 = "-"
percent k n = dp 1 (100 * fromIntegral k / fromIntegral n) ++ "%"

-- | Deaths among attempts, with how many there were.
risk :: [Row] -> String
risk rs = if null rs then "-" else percent (length (filter ((== Died) . rOutcome) rs)) (length rs) ++ " of " ++ show (length rs)

-- | Health lost in an attempt, in full bars.
toll :: Row -> Float
toll r = sum (map snd (rHurt r)) / rHealth r

report :: Int -> [Row] -> IO ()
report jobs rows = do
  putStrLn ("\n" ++ show (length lives) ++ " careers, " ++ show (length rows) ++ " attempts, " ++ show (length crypts) ++ " of them at jobs with crypts and " ++ show (length story) ++ " at the story. "
            ++ show (length [ () | r <- rows, rOutcome r == Lost ]) ++ " got lost, and " ++ show (length [ () | r <- rows, rOutcome r == Withdrew ]) ++ " gave up. Bots had to be freed from walls " ++ show (sum (map rWedged rows)) ++ " times."
            ++ (let worn = filter ((LastBreath `elem`) . rRings) crypts in if null worn then "" else " Last Breath went dark in " ++ show (length (filter rSaved worn)) ++ " of " ++ show (length worn) ++ " attempts by its wearers, who died all the same in " ++ show (length [ () | r <- worn, rSaved r, rOutcome r == Died ]) ++ "."))
  table "Deaths at jobs, by bot" ("" : map show builds) [ show t : [ risk (is t b crypts) | b <- builds ] | t <- talents ]
  table "Deaths in the story" ("" : map show builds) [ show t : [ risk (is t b story) | b <- builds ] | t <- talents ]
  table "Health lost in each job, in full bars" ("" : map show builds) [ show t : [ dp 2 (mean (map toll (is t b crypts))) | b <- builds ] | t <- talents ]
  table "Deaths by danger" ("Danger" : map show talents ++ ["Bars lost", "Minutes", "Kills", "Potions drunk"])
    [ show d : [ risk (filter ((== t) . rTalent) rs) | t <- talents ] ++ [dp 2 (mean (map toll rs)), dp 1 (mean (map rSeconds rs) / 60), dp 0 (mean (map (fromIntegral . rKills) rs)), dp 2 (mean (map (fromIntegral . rPotions) rs))]
    | d <- [0 .. 10], let rs = if d == 0 then story else filter ((== d) . rTier) crypts, not (null rs) ]
  table "Careers, job by job (medians)" ["After job", "Level", "Danger", "Gold", "Best gear owned", "Slashing (Swords)", "Bludgeoning (Maces)", "Stabbing (Daggers)", "Athletics", "Mysticism (Mage)", "Destruction (Mage)"]
    [ show n : show' (middleOf (map rLevelAfter rs)) : show' (middleOf (map rTier rs)) : show' (middleOf (map rGoldAfter rs)) : percent (length (filter geared rs)) (length rs)
      : [ maybe "-" (dp 0) (middleOf [ rSkills r !! k | r <- rs, maybe True (== rBuild r) b ]) | (k, b) <- [(0, Just Swords), (1, Just Maces), (2, Just Daggers), (3, Nothing), (4, Just Mage), (5, Just Mage)] ]
    | n <- [0 .. jobs], let rs = [ r | life <- lives, r : _ <- [filter ((== n) . rJob) (reverse life)] ], not (null rs) ]
  table "Gold spent on magic before each job (means)" ("Job" : kinds ++ ["Gained at the job"])
    [ show n : [ dp 0 (mean [ fromIntegral (sum [ k | r <- job, (s, k) <- rSpent r, s == kind ]) | job <- jobRows ]) | kind <- kinds ] ++ [dp 0 (mean [ fromIntegral (rGoldAfter r - rGold r) | job <- jobRows, r <- take 1 (reverse job), rOutcome r == Done ])]
    | n <- [1 .. jobs], let jobRows = [ rs | life <- lives, let rs = filter ((== n) . rJob) life, not (null rs) ] ]
  table "By enchantment, danger 4 and up" ["", "Deaths", "Bars lost", "Minutes"]
    [ [if null k then "None" else k, risk rs, dp 2 (mean (map toll rs)), dp 1 (mean (map rSeconds rs) / 60)] | (k, rs) <- M.toList (M.fromListWith (++) [ (rCharm r, [r]) | r <- crypts, rTier r >= 4 ]) ]
  table "What hurts, at jobs" ["", "Share of harm", "Killing blows"]
    [ [who, percent' (amount / total), show (length (filter ((== who) . rKiller) crypts))]
    | (who, amount) <- sortOn (negate . snd) (M.toList harm) ]
  forM_ [("land", rTheme), ("goal", rGoal)] $ \(name, f) -> table ("Jobs by " ++ name) ["", "Deaths", "Bars lost", "Minutes"]
    [ [k, risk rs, dp 2 (mean (map toll rs)), dp 1 (mean (map rSeconds rs) / 60)] | (k, rs) <- M.toList (M.fromListWith (++) [ (f r, [r]) | r <- crypts ]) ]
  where
    builds = [minBound .. maxBound]; talents = [minBound .. maxBound]
    is t b = filter (\r -> rTalent r == t && rBuild r == b)
    story = filter ((== 0) . rJob) rows
    crypts = filter (\r -> rJob r > 0 && rGoal r /= "deliver") rows
    lives = M.elems (M.fromListWith (flip (++)) [ ((rBuild r, rTalent r, rSeed r), [r]) | r <- rows ])
    harm = M.fromListWith (+) (concatMap rHurt crypts)
    total = sum (M.elems harm)
    percent' x = dp 1 (100 * x) ++ "%"
    kinds = ["Enchanting", "Rings", "Recharging", "Relighting"]
    show' :: Maybe Int -> String
    show' = maybe "-" show
    geared r = rArmour r == Plate && snd (weaponMake (rWeapon r)) == Silver

-- | Every bot by itself, and with each other build of the same talent for company.
teams :: Int -> Int -> FilePath -> IO [Effort]
teams seeds jobs file = do
  done <- newMVar (0 :: Int)
  let builds = [minBound .. maxBound]
      squads = [ (bots, s) | s <- [1 .. seeds], t <- [minBound .. maxBound], (b, c) <- zip builds (drop 1 builds ++ builds), bots <- [[Bot b t True], [Bot b t True, Bot c t True]] ]
  efforts <- spread [ do let es = teamwork bots s jobs
                         _ <- evaluate (length (show es))
                         modifyMVar_ done (\n -> hPutStr stderr ("\r" ++ show (n + 1) ++ " of " ++ show (length squads)) >> pure (n + 1))
                         pure es
                    | (bots, s) <- squads ]
  hPutStrLn stderr ""
  writeFile file (unlines (map show (concat efforts)))
  pure (concat efforts)

compareTeams :: [Effort] -> IO ()
compareTeams es = table "Alone and together, by danger" ["Danger", "Players", "First tries lost", "All tries lost", "Falls a try", "Helped up", "Bars lost each", "Potions each", "Minutes", "Trips out", "Kills", "Level", "Gave up or lost"]
  [ [name, show n, rate firsts, rate rs, dp 2 (mean [ fromIntegral (siFalls s) | r <- rs, s <- efShares r ] * fromIntegral n), dp 2 (mean [ fromIntegral (efHelped r) | r <- rs ]), dp 2 (mean [ siBars s | r <- rs, s <- efShares r ])
    , dp 2 (mean [ fromIntegral (siPotions s) | r <- rs, s <- efShares r ]), dp 1 (mean (map efSeconds rs) / 60), dp 2 (mean [ fromIntegral (efTrips r) | r <- rs ]), dp 0 (mean [ fromIntegral (maximum (map siKills (efShares r))) | r <- rs ])
    , maybe "-" show (middleOf [ siLevel s | r <- rs, s <- efShares r ]), show (length [ () | r <- rs, efOutcome r `elem` [Lost, Withdrew] ])]
  | (name, tiers) <- [("Story", [0]), ("1 to 3", [1 .. 3]), ("4 to 7", [4 .. 7]), ("8 to 10", [8 .. 10])], n <- [1, 2 :: Int]
  , let rs = [ r | r <- es, efTier r `elem` tiers, length (efTeam r) == n ], not (null rs), let firsts = filter ((== 1) . efTry) rs ]
  where rate rs = show (length (filter ((== Died) . efOutcome) rs)) ++ " of " ++ show (length rs)

duels :: Int -> IO ()
duels n = do
  results <- spread [ do let ds = [ duel (Bot b t True) v a skill tier l k | k <- [1 .. n] ]
                             cell = percent (length (filter duWon ds)) n ++ ", " ++ dp 0 (100 * mean (map duHurt ds)) ++ "%, " ++ dp 0 (mean (map duSeconds ds)) ++ " s"
                         _ <- evaluate (length cell)
                         pure cell
                    | (_, tier, skill, a) <- stages, l <- looks, (b, t, v) <- fighters tier ]
  let perStage = length looks * length (fighters 0)
  forM_ (zip [0 ..] stages) $ \(i, (name, tier, _, _)) ->
    table (name ++ ": won, health lost, time") ("" : [ show b ++ ", " ++ show t | (b, t, _) <- fighters tier ])
      [ (if l == LLich then "sorcerer" else crName (creature l)) : take w (drop (i * perStage + j * w) results) | (j, l) <- zip [0 ..] looks, let w = length (fighters tier) ]
  where
    looks = [LRat, LSkeleton, LGhoul, LWraith, LMimic, LIronbound, LCaller, LLich]
    stages = [("A new player, danger 1", 1, 34, Clothes), ("A seasoned one, danger 5", 5, 50, Chain), ("A veteran, danger 10", 10, 75, Plate)] :: [(String, Int, Float, Armour)]
    fighters :: Int -> [(Build, Talent, Weapon)]
    fighters tier = [ (b, t, v) | t <- [Steady, Expert, Dodger], (b, i, s, g) <- [(Swords, IronSword, SteelSword, SilverSword), (Maces, IronMace, SteelMace, SilverMace), (Daggers, IronDagger, SteelDagger, SilverDagger), (Mage, IronSword, SteelSword, SilverSword)]
                                , let v = if tier < 5 then i else if tier < 10 then s else g ]
