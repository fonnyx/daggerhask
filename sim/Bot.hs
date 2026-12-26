-- | A player that can die. It sees what a player would see, explores crypts
-- room by room, and fights with a human's reactions, or lack of them. It acts
-- only through 'step', as the game itself does.
module Bot
  ( Build (..), Talent (..), Bot (..), Run (..), Tally (..), Mind (..), newRun, noTally, Outcome (..), delve, decide, decideBy, advance, roam, skirmish, tick
  , Want (..), noted, freshMind, finished, wedged, combat, choose, pursue, pathTo, lookRound, middle, mobs, distance
  ) where

import Data.List (isPrefixOf, minimumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Noise (hash)
import Daggerhask.Sprites (Look (..), Material (..), SwingDir (..), Weapon, WeaponKind (..), weaponMake)
import Daggerhask.World

-- | What a bot fights with. The first three keep to one kind of weapon, and
-- throw fire only at wraiths that their weapon cannot hurt.
data Build = Swords | Maces | Daggers | Mage | AllRound deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | How well it plays. The steady and the expert vary their swings and time their
-- blocks, one better than the other. A dodger steps back from blows, and blocks
-- as the steady do only when something lunges.
data Talent = Steady | Expert | Dodger deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | The thrifty never go to an enchanter, for comparison.
data Bot = Bot { btBuild :: !Build, btTalent :: !Talent, btThrifty :: !Bool } deriving (Eq, Ord, Show)

-- | Somewhere in a crypt that a bot means to go.
data Want
  = Room !Node
  | Pull !Int !Node       -- ^ a lever, by the door it opens, and where to stand
  | Pick !(Int, Int, Int) -- ^ loot, by where it lies, in tenths of a metre
  | Prize                 -- ^ whatever it came for, once every room has been seen
  | Exit
  deriving (Eq, Ord, Show)

data Mind = Mind
  { miSeed, miDrawn :: !Int                -- ^ its own dice, apart from the game's
  , miTime :: !Float                       -- ^ seconds spent in this place
  , miNode :: !Node
  , miShut :: !Int                         -- ^ how many barriers were shut when it last looked
  , miCells :: M.Map Node Cell             -- ^ where it could walk now
  , miDist :: M.Map Node Int               -- ^ how far that is, in cells
  , miWant :: !(Maybe Want), miSince :: !Float
  , miBeen :: !(S.Set Want)
  , miPlans :: !(M.Map Int (Maybe Float))  -- ^ for each blow coming, how long before it lands to raise the guard, if at all
  , miEvent :: !Float                      -- ^ when anyone was last hurt
  , miBlind :: !Float                      -- ^ until when to pay no heed to foes out of reach
  , miHome :: !Bool                        -- ^ whether it is on its way out
  , miAt :: !Place, miMoved :: !Float      -- ^ where it was when it last got anywhere, and when
  }

-- | What came of it all, in numbers.
data Tally = Tally
  { taHurt :: !(M.Map String Float)  -- ^ health lost, by what did it
  , taKills :: !(M.Map String Int)
  , taPotions :: !Int
  , taLast :: !String                -- ^ what hurt the bot last
  , taSeconds :: !Float
  , taWedged :: !Int                 -- ^ times it could not move at all, and had to be set free
  } deriving Show

noTally :: Tally
noTally = Tally M.empty M.empty 0 "nothing" 0 0

data Run = Run { rnGame :: !Game, rnMind :: !Mind, rnTally :: !Tally }

newRun :: Int -> Game -> Run
newRun n g = Run g (freshMind n) noTally

freshMind :: Int -> Mind
freshMind n = Mind n 0 0 (-99, 0, 0) (-1) M.empty M.empty Nothing 0 S.empty M.empty 0 0 False (0, 0, 0) 0

data Outcome = Done | Died | Withdrew | Lost deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Seconds in a step: a slow frame, but well inside the time to block.
tick :: Float
tick = 1 / 30

dice :: Mind -> (Float, Mind)
dice m = (hash (miSeed m + 5077) (miDrawn m) 11, m { miDrawn = miDrawn m + 1 })

-- | About as far from 0 as a normal variable.
wobble :: Mind -> (Float, Mind)
wobble m0 = (sqrt (-2 * log (max 1e-4 a)) * cos (2 * pi * b), m2)
  where (a, m1) = dice m0; (b, m2) = dice m1

-- Playing ---------------------------------------------------------------------

-- | Take one step, and keep count of what it did.
advance :: World -> (Mind, Input) -> Run -> Run
advance w (mind, inp) r = noted mind (step w tick inp (rnGame r)) r

-- | Keep count of what a step did, given the game after it.
noted :: Mind -> Game -> Run -> Run
noted mind g' r = settled `seq` Run g' mind' tally'
  where
    g = rnGame r
    -- Nothing may pile up unevaluated over tens of thousands of steps.
    settled = foldl' (flip seq) () (concat (M.elems (gMobs g'))) `seq` foldl' (flip seq) () (concat (M.elems (gItems g'))) `seq` foldl' (flip seq) () (gShots g') `seq` length (gLog g')
    (lost, who) = harmDone g g'
    slain = [ crName (creature (mbLook m')) | (m, m') <- zip (mobs g) (mobs g'), mbState m /= Dead, mbState m' == Dead ]
    struck = lost > 0.01 || or [ mbHealth m /= mbHealth m' | (m, m') <- zip (mobs g) (mobs g') ]
    mind' = mind { miTime = miTime mind + tick, miEvent = if struck then miTime mind else miEvent mind
                 , miAt = if moved then playerAt (gPlayer g') else miAt mind, miMoved = if moved then miTime mind else miMoved mind }
    moved = distance (gPlayer g') (miAt mind) > 1
    t = rnTally r
    tally' = t { taHurt = if lost > 0.01 then M.insertWith (+) who lost (taHurt t) else taHurt t
               , taKills = foldr (\n -> M.insertWith (+) n 1) (taKills t) slain
               , taPotions = taPotions t + max 0 (plPotions (gPlayer g) - plPotions (gPlayer g'))
               , taLast = if lost > 0.01 then who else taLast t
               , taSeconds = taSeconds t + tick }

mobs :: Game -> [Mob]
mobs g = M.findWithDefault [] (gArea g) (gMobs g)

-- | Health lost in a step, and what took it.
harmDone :: Game -> Game -> (Float, String)
harmDone g g' = (max 0 (plHealth p + healed + grown - plHealth p'), who)
  where
    p = gPlayer g; p' = gPlayer g'
    healed = min (plMaxHealth p - plHealth p) (min (plHealing p) (tick * healingPace))
    grown = plMaxHealth p' - plMaxHealth p
    -- Only what was said in this step has all of its time left.
    new = [ s | (t, s) <- gLog g', t >= 5 ]
    strikers = [ crName (creature (mbLook m)) | (m, m') <- zip (mobs g) (mobs g'), Winding _ <- [mbState m], Striking _ <- [mbState m'], distance p (mobAt m') < 2.6 ]
    lichAbout = or [ True | m <- mobs g, mbLook m == LLich, mbState m `notElem` [Dead, Calm] ]
    who | s : _ <- strikers = s
        | length (filter (not . shMine) (gShots g')) < length (filter (not . shMine) (gShots g)) = if lichAbout then "a sorcerer's fire" else "a fire trap"
        | any ("Spikes" `isPrefixOf`) new = "spikes"
        | any ("You land hard" `isPrefixOf`) new = "a fall"
        | otherwise = "something else"

distance :: Player -> Place -> Float
distance = between . playerAt

-- | Explore a crypt from just inside it, until the job there is done and the
-- bot is out again, or it has given up or died.
delve :: Bot -> World -> Run -> (Outcome, Run)
delve bot w r0 = go r0 { rnMind = freshMind (miSeed (rnMind r0) + 1) }
  where
    pl = cryptPlan (wSpec w)
    go r | gScreen g == Slain = (Died, r)
         | gArea g /= Crypt = (if finished g then Done else Withdrew, r)
         -- Wedged somewhere, or going round in circles. A player would load a saved game.
         | miTime (rnMind r) > 2700 || miTime (rnMind r) - max (miMoved (rnMind r)) (miEvent (rnMind r)) > 60 = (Lost, r)
         -- Nobody should ever get stuck for good, but the bot is set free if so, and it is counted.
         | miTime (rnMind r) - miMoved (rnMind r) > 4, wedged w g, let (x, z) = middle (nodeAt (plCells pl) (playerAt (gPlayer g))) =
             go r { rnGame = g { gPlayer = (gPlayer g) { plX = x, plZ = z } }, rnMind = (rnMind r) { miMoved = miTime (rnMind r) }, rnTally = (rnTally r) { taWedged = taWedged (rnTally r) + 1 } }
         | otherwise = go (advance w (decide bot w pl (rnMind r) g) r)
      where g = rnGame r

-- | Whether walking gets the player nowhere, whichever way they turn.
wedged :: World -> Game -> Bool
wedged w g = and [ distance (gPlayer g) (playerAt (gPlayer (iterate (step w tick noInput { inForward = 1 }) (turned a) !! 5))) < 0.05 | a <- [0, pi / 4 .. 6] ]
  where turned a = g { gMobs = M.empty, gShots = [], gPlayer = (gPlayer g) { plYaw = a } }

-- | Has the player done what the crypt was entered for?
finished :: Game -> Bool
finished g = maybe (gQuest g == Recovered) ((== Fulfilled) . jbState) (gJob g)

-- | In the open, do something until it is done, fighting whatever turns up. It
-- gives up after so many seconds.
roam :: Bot -> World -> Float -> (Game -> Bool) -> (Game -> Input) -> Run -> Run
roam bot w limit done idle r0 = go r0 { rnMind = freshMind (miSeed (rnMind r0) + 1) }
  where
    go r | gScreen g == Slain || gScreen g == Playing && done g || miTime (rnMind r) > limit = r
         | gScreen g /= Playing = go (advance w (rnMind r, noInput { inUse = True }) r)
         | otherwise = go (advance w (either (\m -> (m, idle g)) id (combat bot w (\(x, _, z) -> Just (x, z)) Nothing (rnMind r) g)) r)
      where g = rnGame r

-- | Fight whatever is there with nowhere to go.
skirmish :: Bot -> World -> Float -> Run -> Run
skirmish bot w limit = roam bot w limit (\g -> null [ () | m <- mobs g, hostile (mbLook m), mbState m /= Dead ]) (const noInput)

-- Finding the way ---------------------------------------------------------------

-- | Look round again after coming to another cell, or if a way has opened.
lookRound :: World -> Plan -> Game -> Mind -> Mind
lookRound w pl g m
  | node == miNode m && shut == miShut m || M.notMember node cells = m
  | otherwise = m { miNode = node, miShut = shut, miCells = cells, miDist = reachable cells node }
  where
    node = nodeAt (plCells pl) (playerAt (gPlayer g))
    closed = [ baNode b | (l, b) <- barriers w pl, M.notMember (leDoor l) (gDoors g) ]
    shut = length closed
    -- It never finds the vaults.
    cells | shut == miShut m = miCells m
          | otherwise = foldr M.delete (plCells pl) (closed ++ concatMap vaCells (plVaults pl))

barriers :: World -> Plan -> [(Lever, Barrier)]
barriers w pl = zip (lvLevers (wCrypt w)) (plBarriers pl)

middle :: Node -> (Float, Float)
middle (x, z, _) = ((fromIntegral x + 0.5) * cellSize, (fromIntegral z + 0.5) * cellSize)

-- | The next point to walk to on the way to a place, if there is a way.
pathTo :: Plan -> Mind -> Int -> Place -> Maybe (Float, Float)
pathTo pl m furthest q@(x, _, z) = case M.lookup node (miDist m) of
  Just d | d <= 1 -> Just (x, z)
         | d <= furthest -> Just (middle (back d node))
  _ -> Nothing
  where
    node = nodeAt (plCells pl) q
    back d n | d <= 1 = n
             | n' : _ <- [ c | c <- nextTo (miCells m) n, M.lookup c (miDist m) == Just (d - 1) ] = back (d - 1) n'
             | otherwise = n

decide :: Bot -> World -> Plan -> Mind -> Game -> (Mind, Input)
decide bot w pl mind0 g = decideBy (const Nothing) (pursue bot w pl g . choose w pl g) bot w pl mind0 g

-- | The same, given what matters more than anything but a fight, and where to
-- go when there is nothing else to see to.
decideBy :: (Mind -> Maybe (Mind, Input)) -> (Mind -> (Mind, Input)) -> Bot -> World -> Plan -> Mind -> Game -> (Mind, Input)
decideBy urgent onward bot w pl mind0 g
  | gScreen g /= Playing = (mind0, noInput { inUse = True })
  | Right r <- fighting = r
  | Just r <- urgent mind = r
  | not (inDanger w g), plPotions p > 0, plHealth p + plHealing p < 0.55 * plMaxHealth p = (mind, noInput { inDrink = True })
  | not (inDanger w g), weary = (mind, noInput)
  | otherwise = onward mind
  where
    p = gPlayer g
    exitGate = case [ (ptX q, ptY q, ptZ q) | q <- lvPortals (wCrypt w), ptService q == LeaveCrypt ] of q : _ -> q; [] -> fst (lvStart (wCrypt w))
    looked = lookRound w pl g mind0
    fighting = combat bot w (pathTo pl ready 14) (Just (pathTo pl ready 1000 exitGate)) ready g
    mind = either id fst fighting
    -- Out of potions and badly hurt: better to come back another day.
    ready = looked { miHome = miHome looked || finished g || plPotions p == 0 && plHealth p + plHealing p < 0.35 * plMaxHealth p }
    weary = plHealing p > 0 && plHealth p < 0.9 * plMaxHealth p || plFatigue p < 0.4 * plMaxFatigue p || plMagicka p < 0.95 * magickaCap p && btBuild bot `elem` [Mage, AllRound]

-- | Decide where to go, if that is not settled.
choose :: World -> Plan -> Game -> Mind -> Mind
choose w pl g m
  | miHome m = want Exit
  | Just q@(Pick _) <- miWant m, stillGood q = m  -- even if something hides it for a moment
  | Just q <- nearest [ (Pick (tag i), at i) | i <- loot ] = want q
  | Just q <- miWant m, stillGood q = m
  | Just q <- nearest ([ (Room n, placeOf n) | (_, c) <- plRooms pl, let n = centreCell c ] ++ [ (Pull (leDoor l) n, placeOf n) | (l, b) <- barriers w pl, M.notMember (leDoor l) (gDoors g), let n = baLever b ]) = want q
  | M.notMember (plBoss pl) (miDist m) && not (S.null (miBeen m)) = m { miBeen = S.empty }  -- something was passed over
  | otherwise = want Prize
  where
    p = gPlayer g
    want q | miWant m == Just q = if miTime m - miSince m > 120 && q `notElem` [Exit, Prize] then m { miBeen = S.insert q (miBeen m), miWant = Nothing } else m
           | otherwise = m { miWant = Just q, miSince = miTime m }
    stillGood q = S.notMember q (miBeen m) && miTime m - miSince m < 120 && case q of
      Room _ -> True
      Pull d _ -> M.notMember d (gDoors g)
      Pick t -> t `elem` map tag (M.findWithDefault [] Crypt (gItems g))
      _ -> False
    nearest qs = case [ (d, q) | (q, at') <- qs, S.notMember q (miBeen m), Just d <- [M.lookup (nodeAt (plCells pl) at') (miDist m)] ] of
      [] -> Nothing
      ds -> Just (snd (minimumBy (comparing fst) ds))
    placeOf n = let (x, z) = middle n in (x, maybe 0 cFloor (M.lookup n (plCells pl)), z)
    at i = (itX i, itY i, itZ i)
    loot = [ i | i <- M.findWithDefault [] Crypt (gItems g), abs (itY i - plY p) < 2, distance p (at i) < 9, sightline w g (headAt (playerAt p)) (headAt (at i)) ]
    centreCell (Chamber x z k wide deep) = (x + wide `div` 2, z + deep `div` 2, k)

tag :: Item -> (Int, Int, Int)
tag i = (round (itX i * 10), round (itY i * 10), round (itZ i * 10))

-- | Go where it means to, opening doors on the way and jumping traps that it
-- notices.
pursue :: Bot -> World -> Plan -> Game -> Mind -> (Mind, Input)
pursue bot w pl g m = case miWant m of
  Just Exit | distance p portal < 1.9 -> (m, noInput { inUse = True, inTurn = bearing gate })
            | otherwise -> walkTo portal
  Just q@(Room n) | distance p (inCell n) < 1.3 -> (m { miBeen = S.insert q (miBeen m), miWant = Nothing }, noInput)
                  | otherwise -> walkTo (inCell n)
  Just (Pull d n) | distance p (inCell n) < 0.9, l : _ <- [ l | l <- lvLevers (wCrypt w), leDoor l == d ] -> (m, noInput { inUse = True, inTurn = bearing (leX l, leZ l) })
                  | otherwise -> walkTo (inCell n)
  Just (Pick (x, y, z)) -> walkTo (fromIntegral x / 10, fromIntegral y / 10, fromIntegral z / 10)
  Just Prize | q : _ <- mobs g, distance p (mobAt q) < 2.4, not (hostile (mbLook q)) -> (m, noInput { inUse = True, inTurn = bearing (mbX q, mbZ q) })
             | Just (Slay _) <- fmap jbGoal (gJob g), q : _ <- mobs g -> walkTo (mobAt q)
             | Just (Rescue _) <- fmap jbGoal (gJob g), q : _ <- mobs g -> walkTo (mobAt q)
             | i : _ <- [ i | i <- M.findWithDefault [] Crypt (gItems g), itLoot i == LootRelic ] -> walkTo (itX i, itY i, itZ i)
  _ -> walkTo (inCell (plBoss pl))
  where
    p = gPlayer g
    near = nearTo p
    bearing = bearingTo p
    (gate, portal) = case [ q | q <- lvPortals (wCrypt w), ptService q == LeaveCrypt ] of
      q : _ -> ((ptX q, ptZ q), (ptX q, ptY q, ptZ q))
      [] -> ((0, 0), (0, 0, 0))
    inCell n = let (x, z) = middle n in (x, maybe 0 cFloor (M.lookup n (plCells pl)), z)
    walkTo q = case pathTo pl m 1000 q of
      Nothing -> (m { miBeen = maybe id S.insert (miWant m) (miBeen m), miWant = Nothing }, noInput { inForward = 1, inTurn = bearing (middle (miNode m)) })
      Just t | shut : _ <- doorsNear t -> (m, noInput { inTurn = bearing (dX shut, dZ shut), inUse = isNothing (opening shut) })
             | plate : _ <- plates -> (m, noInput { inTurn = bearing (tpX plate, tpZ plate), inForward = 1, inRun = True, inJump = True })
             | otherwise -> (m, noInput { inTurn = bearing t, inForward = 1 })
    doors = zip [0 :: Int ..] (V.toList (lvDoors (wCrypt w)))
    doorsNear t = [ d | (i, d) <- doors, Hinged <- [dMake d], abs (dY d - plY p) < 2, near (dX d, dZ d) < 2.2, doorOpenness g i < 0.7
                      , abs (dX d - fst t) + abs (dZ d - snd t) < 2.6, cos (bearing (dX d, dZ d)) > 0 || near (dX d, dZ d) < 0.6 || near t < 0.2 || cos (bearing (dX d, dZ d) - bearing t) > 0.3 ]
    opening d = listToMaybe [ () | (i, e) <- doors, dX e == dX d, dZ e == dZ d, dY e == dY d, Just (DoorState _ True) <- [M.lookup i (gDoors g)] ]
    -- Which plates it notices is settled once for each.
    heed = if btTalent bot == Expert then 0.97 else 0.88
    plates = [ t | (i, t) <- zip [0 ..] (V.toList (lvTraps (wCrypt w))), hash (miSeed m + 31) i 3 < heed || M.member i (gTraps g)
                 , distance p (tpX t, tpY t, tpZ t) < 1.5, cos (bearing (tpX t, tpZ t)) > 0.5 ]

nearTo :: Player -> (Float, Float) -> Float
nearTo p (x, z) = sqrt ((plX p - x) ^ (2 :: Int) + (plZ p - z) ^ (2 :: Int))

bearingTo :: Player -> (Float, Float) -> Float
bearingTo p (x, z) = wrapped (atan2 (x - plX p) (z - plZ p) - plYaw p)
  where wrapped a = a - 2 * pi * fromIntegral (floor ((a + pi) / (2 * pi)) :: Int)

-- Fighting ------------------------------------------------------------------------

-- | What to do about foes in sight and fire in the air, or else only what it
-- makes of things. It is given a way to places, and the first point on the way
-- out if there is somewhere to run to.
combat :: Bot -> World -> (Place -> Maybe (Float, Float)) -> Maybe (Maybe (Float, Float)) -> Mind -> Game -> Either Mind (Mind, Input)
combat bot w way escape mind0 g
  | null foes && null fire = Left mind
  -- Potions take their time, so it drinks well before it has to, and the next
  -- one as the last runs out.
  | plHealth p < 0.6 * plMaxHealth p && plHealing p < 1.5 * healingPace && plPotions p > 0 = Right (mind, noInput { inDrink = True })
  | Just (Just t) <- escape, plHealth p < 0.25 * plMaxHealth p, plPotions p == 0, (_, _, d) : _ <- foes, d < 12 =
      Right (mind { miHome = True }, (toward t) { inRun = True, inBlink = d < 3 && gBlink g <= 0 && plMagicka p >= blinkCost })
  | (_, q) : _ <- sortOn fst (blows ++ flames) = Right (mind, noInput { inGuard = True, inTurn = turn q })
  | (_, m, _) : _ <- dodged = Right (mind, noInput { inForward = -1, inTurn = turn (mbX m, mbZ m) })
  | a : _ <- wayBack = Right (mind, noInput { inForward = cos a, inStrafe = sin a, inRun = plFatigue p > 30, inTurn = maybe 0 (\(_, m, _) -> turn (mbX m, mbZ m)) (listToMaybe foes) })
  | Just n <- better, gSwing g == Nothing = Right (mind, noInput { inChoice = Just n })
  | otherwise = case foes of
      [] -> Left mind
      f : _ -> Right (attack f)
  where
    p = gPlayer g
    talent = btTalent bot; build = btBuild bot
    turn = max (-0.4) . min 0.4 . bearingTo p
    toward t = noInput { inTurn = turn t, inForward = 1 }
    casts = build `elem` [Mage, AllRound] && plMagicka p >= spellCost p Firebolt
    foes = sortOn (\(_, _, d) -> d)
      [ (i, m, d) | (i, m) <- zip [0 :: Int ..] (mobs g), hostile (mbLook m), mbState m /= Dead, abs (mbY m - plY p) < 2.2
      , let d = distance p (mobAt m), d < 14, d < 2.6 || miTime mind0 >= miBlind mind0
      , mbLook m /= LMimic || mbState m /= Calm || d < 5 && hash (miSeed mind0 + 77) i 1 < wary
      , sightline w g (headAt (playerAt p)) (headAt (mobAt m))
      , d < 2.6 || isJust (way (mobAt m)) || casts && not (warded m) ]
    -- Nobody stands still among three foes, or lets themselves be hit while a
    -- potion works. It gets clear of them all if there is a way, still facing
    -- the nearest, and fights on if there is none.
    wayBack = [ a | length [ () | d <- now, d < 2.6 ] >= 3 || plHealth p < 0.4 * plMaxHealth p && plHealing p > 0 && or [ d < 4 | d <- take 1 now ]
                  , (gain, a) <- take 1 (sortOn (negate . fst) [ (after a - minimum now, a) | a <- [0, pi / 4 .. 6], and [ open (plX p + k * sin (plYaw p + a)) (plZ p + k * cos (plYaw p + a)) | k <- [0.5, 1, 1.5] ] ]), gain > 0.6 ]
    now = [ d | (_, _, d) <- foes ]
    after a = minimum [ distance p { plX = plX p + 1.5 * sin (plYaw p + a), plZ = plZ p + 1.5 * cos (plYaw p + a) } (mobAt m) | (_, m, _) <- foes ]
    open x z = not (or [ blockedAt w g (x + i) (plY p) (z + j) | i <- [-0.35, 0.35], j <- [-0.35, 0.35] ])
    -- How often it sees through a mimic.
    wary = if talent == Expert then 0.8 else 0.5
    fire = [ s | s <- gShots g, not (shMine s), closing s > 0 ]
    closing s = (plX p - shX s) * shDX s + (plZ p - shZ s) * shDZ s
    winding = [ f | f@(_, m, d) <- foes, Winding _ <- [mbState m], d < 2.9 ]

    -- Plan for each blow as it is first seen coming. Nobody reacts at once.
    mind = quiet (foldl' plan' mind0 { miPlans = M.filterWithKey (\i _ -> i `elem` coming) (miPlans mind0) } [ i | i <- coming, M.notMember i (miPlans mind0) ])
    coming = [ i | (i, _, _) <- winding ] ++ [ 1000 | not (null fire) ]
    lunges m = crLunge (creature (mbLook m)) > 0
    -- Whether it means to block this one, not step back from it.
    stands m = talent /= Dodger || lunges m
    plan' m i = let (r, m1) = dice m; (e, m2) = wobble m1
                in m2 { miPlans = M.insert i (case if or [ True | (j, o, _) <- winding, j == i, stands o ] && talent == Dodger then Steady else talent of
                      Steady -> if r < 0.9 then Just (0.08 + 0.1 * e) else Nothing
                      Expert -> if r < 0.97 then Just (0.08 + 0.045 * e) else Nothing
                      Dodger -> if r < 0.9 then Just (max 0.15 (0.23 + 0.04 * e)) else Nothing) (miPlans m2) }
    -- Give up for a while on foes that nothing comes of, such as any behind bars.
    quiet m | not (null foes), miTime m - miEvent m > 20, miTime m >= miBlind m = m { miBlind = miTime m + 12, miEvent = miTime m + 12 }
            | otherwise = m
    planned i = fromMaybe Nothing (M.lookup i (miPlans mind))
    -- For a dodger, a plan is how long it takes to see the blow coming.
    dodged = [ f | f@(i, m, _) <- winding, not (stands m), Winding left <- [mbState m], Just wait <- [planned i], crWindUp (creature (mbLook m)) - left >= wait ]
    react = 0.2
    blows = [ (left, (mbX m, mbZ m)) | (i, m, _) <- winding, stands m, Winding left <- [mbState m], Just lead <- [planned i], left <= min lead (crWindUp (creature (mbLook m)) - react) ]
    flames = [ (eta, (shX s, shZ s)) | talent /= Dodger, Just lead <- [planned 1000], s <- fire
             , let eta = sqrt ((shX s - plX p) ^ (2 :: Int) + (shZ s - plZ p) ^ (2 :: Int)) / max 1 (sqrt (shDX s ^ (2 :: Int) + shDZ s ^ (2 :: Int))) - 0.05, eta <= max 0.04 lead ]
    -- Whether a blow would land before a swing is over.
    pressed = or [ True | (i, m, _) <- winding, stands m, Winding left <- [mbState m], Just lead <- [planned i], left - lead < swingTime (plWeapon p) + 0.03 ]

    better = case foes of
      (_, m, _) : _ | let best = bestWeapon build p m, best /= plWeapon p -> lookup best (zip (carried p) [1 ..])
      _ -> Nothing

    attack (_, m, d)
      | Just inp <- spell = (aimed, inp)
      | build == Mage, plMagicka p >= spellCost p Firebolt, not (warded m), d < 5 =
          (mind, noInput { inTurn = turn at, inForward = -1, inBlink = d < 2.5 && plMagicka p >= 24 && gBlink g <= 0 })
      | d < 3.05, abs (bearingTo p at) < 0.4, swing /= Nothing, plFatigue p >= 8 = (rolled, swung)
      | d > 2.1 || isNothing (way (mobAt m)) = case if d < 3.5 then Just at else way (mobAt m) of
          Just t | or [ True | (i, _, _) <- winding, isJust (planned i) ] -> (mind, noInput { inTurn = turn at })
                 | otherwise -> (mind, (toward t) { inRun = d > 3.5 && mbLook m `elem` [LCaller, LLich] && plFatigue p > 30 })
          Nothing -> (mind, noInput { inTurn = turn at })
      | otherwise = (mind, noInput { inTurn = turn at })
      where
        at = (mbX m, mbZ m)
        swung = (noInput { inTurn = turn at, inSwing = swing, inAimed = True, inForward = if d > 2.1 && null winding then 1 else 0 })
        close = length [ () | (_, _, e) <- foes, e < 2.6 ]
        (r1, rolled) = dice mind
        swing | committed False g || pressed = Nothing
              | d >= 2.6 = Just SwingUp
              | otherwise = Just (following (maybe (flDir (gFlow g)) (Just . fst) (gSwing g)))
        following from | close >= 2 = if from == Just SwingLeft then SwingRight else SwingLeft
                       | from == Just SwingDown = if r1 < 0.5 then SwingLeft else SwingRight
                       | otherwise = SwingDown

        -- A spell, if one is called for, or a change to the right one.
        spell | gCast g /= Nothing = Nothing
              | Just (s, (_, t, e)) <- wanted = if plSpell p /= s then Just noInput { inSpell = True, inTurn = turn at } else if abs (bearingTo p (mbX t, mbZ t)) > 0.4 then Just noInput { inTurn = turn (mbX t, mbZ t) } else
                  Just noInput { inCast = True, inTurn = bearingTo p (mbX t, mbZ t) + err, inLook = atan2 (mbY t + 0.55 * crHeight (creature (mbLook t)) - plY p - 1.65) e - plPitch p }
              | otherwise = Nothing
        (e0, aimed) = wobble mind
        err = e0 * 0.02
        thawed = [ f | f@(_, o, e) <- foes, e < 7, not (warded o), case mbState o of Frozen _ -> False; Calm -> False; _ -> True ]
        wanted
          | build `elem` [Mage, AllRound], length thawed >= 2, plMagicka p >= spellCost p Frostbind + spellCost p Firebolt, f : _ <- thawed = Just (Frostbind, f)
          | plMagicka p < spellCost p Firebolt = Nothing
          | (i, o, e) : _ <- [ f | f@(_, o, _) <- foes, not (warded o) ], build == Mage || build == AllRound && e > 3.5 || mbLook o == LWraith && snd (weaponMake (plWeapon p)) /= Silver = Just (Firebolt, (i, o, e))
          | otherwise = Nothing

-- | The best that it carries for a foe, going by what the menus say. Bots that
-- keep to one kind of weapon only choose among those.
bestWeapon :: Build -> Player -> Mob -> Weapon
bestWeapon build p m = case filter allowed (carried p) of
  [] -> plWeapon p
  ws -> snd (maximum [ (worth v, v) | v <- ws ])
  where
    allowed v = case build of Swords -> kind v == Sword; Maces -> kind v == Mace; Daggers -> kind v == Dagger; _ -> True
    kind = fst . weaponMake
    worth v = weaponWorth v * weakness (damageType v) (mbLook m) * (if crBody (creature (mbLook m)) == OfMist && snd (weaponMake v) /= Silver then 0.3 else 1)
      -- One that is enchanted, unless its fire would only be drunk.
      * (case charmOn p v of Just c | chLeft c > 0 -> if chKind c == Flame && warded m then 0.8 else 1.25; _ -> 1)

-- | Damage a second, from the numbers shown in menus.
weaponWorth :: Weapon -> Float
weaponWorth v = sum (numbers (weaponStats v)) / swingTime v
  where
    numbers s = case dropWhile (`notElem` digits) s of
      "" -> []
      t -> let (n, rest) = span (`elem` digits) t in fromIntegral (read n :: Int) : numbers rest
    digits = "0123456789" :: String
