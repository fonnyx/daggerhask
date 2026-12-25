-- | Bots that play together, for judging how hard the game is for more than
-- one. A team of one goes through just the same, to compare them with. They are
-- put down at the gates of crypts, so journeys and wolves play no part.
module Team (Effort (..), Share (..), teamwork, partake, atGate) where

import qualified Data.Map.Strict as M

import Bot
import Career
import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Noise (hash)
import Daggerhask.Overworld (arrival)
import Daggerhask.Province
import Daggerhask.World

-- | One go at one crypt. Job 0 is the story.
data Effort = Effort
  { efTeam :: [(Build, Talent)], efSeed, efJob, efTry, efTier :: !Int
  , efOutcome :: !Outcome            -- ^ 'Died' if nobody was left standing
  , efSeconds :: !Float
  , efTrips :: !Int                  -- ^ times that they left to recover
  , efHelped :: !Int                 -- ^ times that somebody was helped up
  , efFreed :: !Int                  -- ^ times that somebody had to be freed from a wall
  , efShares :: [Share]
  } deriving (Show, Read)

-- | One bot's part in it.
data Share = Share
  { siBars :: !Float                 -- ^ health lost, in full bars
  , siFalls, siKills, siPotions, siLevel, siGold :: !Int
  } deriving (Show, Read)

data Squad = Squad
  { sqGame :: !Game
  , sqRuns :: !(M.Map Int (Bot, Run))  -- ^ each with the game as they see it
  , sqFalls :: !(M.Map Int Int), sqHelped :: !Int }

-- | The story's crypt, and then so many jobs with crypts. As in 'career', a
-- team that dies goes back to when it set out, and gives up in the end.
teamwork :: [Bot] -> Int -> Int -> [Effort]
teamwork bots seed jobs = go 0 1 begun { gQuest = Seeking }
  where
    team = zip [0 ..] bots
    world = buildWorld seed
    begun = each shop (foldl' (\g (k, _) -> join k (gPlayer (newGame world seed)) g) (newGame world seed) { gScreen = Playing } (drop 1 team))
    each f g = seenBy 0 (foldl' (\h (k, b) -> f b (seenBy k h)) g team)
    luck job try k = 1 + floor (hash (seed * 31 + job) (try + 100 * length bots) (90 + k) * 1e6 :: Float) :: Int
    patience = 4
    go job try g
      | job > jobs = []
      | efOutcome e == Done = e : go (job + 1) (1 :: Int) paid
      | try >= patience = e : go (job + 1) 1 (if job == 0 then begun { gQuest = Rewarded } else g { gJobsOffered = gJobsOffered g + 1 })
      | otherwise = e : go job (try + 1) g
      where
        w0 = worldFor world g
        ask = until notDelivery (pick w0 "Hear about another") (pick w0 "Ask about work" (menu Tavern g))
        notDelivery h = case jbGoal (jobOnOffer h) of Deliver _ -> False; _ -> True
        out | job == 0 = g
            | otherwise = pick w0 "Take the job" ask
        w = worldFor world out
        (o, trips, end) = venture bots w 0 (Squad out (M.fromList [ (k, (b, newRun (luck job try k) (seenBy k out))) | (k, b) <- team ]) M.empty 0)
        paid | job == 0 = recovered team w (goHome (sqGame end)) { gQuest = Rewarded }
             | otherwise = recovered team w (pick w "Collect your pay" (menu Tavern (goHome (sqGame end))))
        e = Effort
          { efTeam = [ (btBuild b, btTalent b) | b <- bots ], efSeed = seed, efJob = job, efTry = try, efTier = maybe 0 jbTier (gJob out), efOutcome = o
          , efSeconds = maximum [ taSeconds (rnTally r) | (_, r) <- M.elems (sqRuns end) ], efTrips = trips, efHelped = sqHelped end, efFreed = sum [ taWedged (rnTally r) | (_, r) <- M.elems (sqRuns end) ]
          , efShares = [ Share { siBars = sum (M.elems (taHurt t)) / plMaxHealth p, siFalls = M.findWithDefault 0 k (sqFalls end), siKills = sum (M.elems (taKills t)), siPotions = taPotions t, siLevel = charLevel p, siGold = plGold p }
                       | (k, (_, r)) <- M.toList (sqRuns end), let t = rnTally r, let p = gPlayer (rnGame r) ] }

-- | Put everyone who can walk at the settlement where the job was given.
goHome :: Game -> Game
goHome g = foldl' put g { gShots = [] } (living g)
  where
    (x, z, yaw) = arrival (townAt (maybe 0 jbHome (gJob g)))
    put h k = seenBy (gSelf h) (let v = seenBy k h in v { gArea = Wilds, gScreen = Playing, gPlayer = (gPlayer v) { plX = x, plZ = z, plY = groundAt x z, plYaw = yaw } })

-- | Sleep if anyone has reason to, and then everyone spends what they have.
recovered :: [(Int, Bot)] -> World -> Game -> Game
recovered team w g = seenBy 0 (foldl' (\h (k, b) -> shop b (seenBy k h) { gScreen = Playing }) slept team)
  where
    p k = playerOf' k g
    needy = not (null (downed g)) || or [ plHealth (p k) < 0.9 * plMaxHealth (p k) | k <- party g ] || (let h = snd (timeOfDay (gClock g)) / 60 in h > 15 || h < 6)
    slept | needy = foldl' (\h k -> (pick w "Rest until morning" (menu Tavern (purse (seenBy k h)))) { gScreen = Playing }) g (living g)
          | otherwise = g
    -- Nobody is left lying for want of a few coins.
    purse h = if null (downed h) then h else h { gPlayer = (gPlayer h) { plGold = max 8 (plGold (gPlayer h)) } }

playerOf' :: Int -> Game -> Player
playerOf' k = gPlayer . seenBy k

-- | Two bots who have just gone into the story's crypt.
atGate :: [Bot] -> Int -> (World, Game)
atGate bots seed = (w, foldl' (\g (k, b) -> seenBy 0 (knock w gate (shop b (seenBy k g) { gScreen = Playing }))) party' (zip [0 ..] bots))
  where
    w = buildWorld seed
    g0 = (newGame w seed) { gScreen = Playing, gQuest = Seeking }
    party' = foldl' (\g k -> join k (gPlayer g0) g) g0 [1 .. length bots - 1]
    gate = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds w), ptService q == EnterCrypt 0 ] of q : _ -> q; [] -> (0, 0)

venture :: [Bot] -> World -> Int -> Squad -> (Outcome, Int, Squad)
venture bots w trips s0 = case delveAll w inside of
  (Withdrew, s) | trips < 6 -> venture bots w (trips + 1) (onAll (recovered (zip [0 ..] bots) w . goHome) s)
  (o, s) -> (o, trips, s)
  where
    inside = onAll (\g -> foldl' (\h k -> seenBy (gSelf g) (knock w gate (seenBy k h))) g (living g)) s0
    site = maybe 0 jbSite (gJob (sqGame s0))
    gate = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds w), ptService q == EnterCrypt site ] of q : _ -> q; [] -> (0, 0)

-- | Change the game between crypts, and have everyone look round afresh.
onAll :: (Game -> Game) -> Squad -> Squad
onAll f s = s { sqGame = g, sqRuns = M.mapWithKey (\k (b, r) -> (b, r { rnGame = seenBy k g, rnMind = freshMind (miSeed (rnMind r) + 1) })) (sqRuns s) }
  where g = f (sqGame s)

-- | As 'delve', but for however many there are. It ends when nobody is left
-- inside who can still walk.
delveAll :: World -> Squad -> (Outcome, Squad)
delveAll w = go
  where
    pl = cryptPlan (wSpec w)
    go s
      | null (living g) = (Died, s)
      | null inside = (if finished g then Done else Withdrew, s)
      | time > 2700 || time - maximum [ max (miMoved m) (miEvent m) | m <- minds ] > 60 = (Lost, s)
      | k : _ <- stuck = go (free k)
      | otherwise = go (stepped (M.fromList [ (k, act k) | k <- inside ]))
      where
        g = sqGame s
        inside = [ k | k <- living g, gArea (seenBy k g) == Crypt ]
        mindOf k = rnMind (snd (sqRuns s M.! k))
        minds = map mindOf inside
        time = maximum (map miTime minds)
        stuck = [ k | time - fromIntegral (floor time :: Int) < tick, k <- inside, time - miMoved (mindOf k) > 4, wedged w (seenBy k g) ]
        free k = s { sqGame = g', sqRuns = M.adjust (\(b, r) -> (b, r { rnGame = seenBy k g', rnMind = (rnMind r) { miMoved = time }, rnTally = (rnTally r) { taWedged = taWedged (rnTally r) + 1 } })) k (sqRuns s) }
          where h = seenBy k g; (x, z) = middle (nodeAt (plCells pl) (playerAt (gPlayer h)))
                g' = seenBy (gSelf g) h { gPlayer = (gPlayer h) { plX = x, plZ = z } }
        -- One leaves with all, or none.
        leaving = any miHome minds || length inside < length (living g)
        act k = partake (fst (sqRuns s M.! k)) w pl inside (mindOf k) { miHome = leaving } (seenBy k g)
        stepped acts = Squad g' runs falls helped
          where
            g' = stepAll w tick (M.map snd acts) g
            runs = M.mapWithKey (\k (b, r) -> let r' = noted (maybe (rnMind r) fst (M.lookup k acts)) (seenBy k g') r in rnGame r' `seq` (b, r')) (sqRuns s)
            falls = foldl' (\m k -> M.insertWith (+) k 1 m) (sqFalls s) [ k | k <- living g, k `elem` downed g' ]
            helped = sqHelped s + length [ () | k <- downed g, k `elem` living g' ]

-- | What a bot does in a team. The first of those inside leads the way, and
-- waits for stragglers; the others keep up with it. Everyone fights whatever
-- they see, and helps up whoever has fallen before going on.
partake :: Bot -> World -> Plan -> [Int] -> Mind -> Game -> (Mind, Input)
partake bot w pl inside mind g = decideBy helping onward bot w pl mind g
  where
    p = gPlayer g
    others = [ k | k <- inside, k /= gSelf g ]
    place k = playerAt (playerOf' k g)
    leader = foldr const (gSelf g) inside
    walk m (x, y, z) = let (m', inp) = pursue bot w pl g m { miWant = Just (Pick (round (x * 10), round (y * 10), round (z * 10))) } in (m' { miWant = miWant m, miBeen = miBeen m }, inp)
    bearing (x, _, z) = let a = atan2 (x - plX p) (z - plZ p) - plYaw p in a - 2 * pi * fromIntegral (round (a / (2 * pi)) :: Int)
    helping m = case [ (distance p q, q) | k <- downed g, let v = seenBy k g, gArea v == Crypt, let q = playerAt (gPlayer v), pathTo pl m 1000 q /= Nothing ] of
      [] -> Nothing
      qs | gHelping g /= Nothing -> Just (m, noInput)
         | d < 1.2 -> Just (m, noInput { inUse = True, inTurn = bearing q })
         | otherwise -> Just (walk m q)
        where (d, q) = minimum qs
    onward m
      | gSelf g /= leader = if distance p (place leader) < 3 then (m, noInput) else walk m (place leader)
      -- Not for ever, in case somebody cannot get there.
      | or [ distance p (place k) > 8 | k <- others ], (floor (miTime m) :: Int) `mod` 40 < 25 = (m, noInput)
      | otherwise = pursue bot w pl g (choose w pl g m)
