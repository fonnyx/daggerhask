-- | Checks on fixed steps, on arithmetic that is the same everywhere, and on two
-- linked copies of a game.
module Linked (linkedTests) where

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import GHC.Float (castFloatToWord32, double2Float, float2Double)

import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Noise (hash)
import Daggerhask.Pace
import Daggerhask.Rollback
import Daggerhask.Sprites (SwingDir (..))
import qualified Daggerhask.Trig as Trig
import Daggerhask.World
import Wire

linkedTests :: World -> [(String, Bool)]
linkedTests world =
  [ ("angles: are as good as the system's", and [ close (Trig.sin a) (sin (float2Double a)) && close (Trig.cos a) (cos (float2Double a)) | a <- angles ]
      && and [ close (Trig.atan2 a b) (atan2 (float2Double a) (float2Double b)) | (a, b) <- zip angles (drop 1 angles) ])
  -- Worked out once, so that any machine which disagrees fails.
  , ("angles: are the same as on every other machine", fingerprint == 244329040)
  , ("angles: along the axes are exact", [ Trig.atan2 a b | (a, b) <- axes ] == [ atan2 a b | (a, b) <- axes ] && Trig.sin 0 == 0 && Trig.cos 0 == 1)
  , ("pace: the same time is as many steps at any frame rate", and [ abs (length (fst (frames (replicate (10 * fps) (1 / fromIntegral fps)) (const noInput))) - 600) <= 1 | fps <- [20, 30, 59, 60, 61, 75, 120, 144, 240] ])
  , ("pace: whatever is pressed counts once, and turning adds up", and [ pressedOnce fps | fps <- [25, 60, 144, 240] ])
  , ("pace: a long wait is not made up for", length (fst (pace 5 (0, 0) noInput begin)) == 3 && null (fst (pace 0.001 (0, 0) noInput (snd (pace 5 (0, 0) noInput begin)))))
  , ("pace: what is drawn lies between two steps, and ends up at the later", drawn)
  , ("linked: both see the same game, which is the one that was really played", and
      [ true' w g t && fst (settled (sdPeer (fst (tkSides t)))) > 420
      | (line, (w, g)) <- zip (cycle lines') outings, let t = talk line 480 w g ])
  , ("linked: no lag means no guessing wrong for long, and lag never stops anyone", and
      [ waits <= 12 && all (> 460) steps | line <- take 3 lines', let t = talk line 480 world village, let waits = maximum (map sdWaits (sides t)), let steps = map (played . sdPeer) (sides t) ])
  , ("linked: whoever starts early or has a fast clock waits for the other", and
      [ abs (played (sdPeer a) - played (sdPeer b)) <= 4 && true' world village t
      | clock <- [\k n -> k == 0 || n > 40, \k n -> k == 1 || n `mod` 50 /= 0], let t = converse late clock antics (const ()) (0, 1) world village !! 1500, let (a, b) = tkSides t ])
  , ("linked: a line that is cut stops both, and they go on when it is mended", cut)
  , ("linked: a crypt that a friend opens is there for both, whatever was guessed", opened)
  , ("linked: a difference is noticed", noticed)
  , ("linked: a checksum is the same from any view, and not of any other game", checksum village == checksum (seenBy 1 village) && checksum village /= checksum village { gRolls = 1 })
  ]
  where
    angles = [ (hash 1 i 0 - 0.5) * s | s <- [0.01, 3, 7, 300], i <- [0 .. 3000] ] :: [Float]
    close a b = abs (a - double2Float b) <= 1.2e-7 * max 0.001 (abs a)
    axes = [ (a, b) | a <- [0, -0.0, 1, -1], b <- [0, -0.0, 1, -1] ] :: [(Float, Float)]
    fingerprint = foldl' (\h x -> (h * 31 + fromIntegral (castFloatToWord32 x)) `mod` 1000000007) (7 :: Int) (concat [ [Trig.sin a, Trig.cos a, Trig.atan2 a b, sqrt (abs a)] | (a, b) <- zip angles (drop 1 angles) ])

    -- Play through some frames, given how long each is and what was done in it.
    frames ts did = foldl' (\(is, p) (i, t) -> let (new, p') = pace t (0.5, 0) (did i) p in (is ++ new, p')) ([], begin) (zip [0 :: Int ..] ts)
    pressedOnce fps = length (filter inUse is) == 7 && length [ () | Just _ <- map inSwing is ] == 7 && abs (sum (map inTurn is) - (0.01 * fromIntegral (length ts) + 0.5 * sum (map realToFrac ts))) < 0.05  -- some may still wait for a step
      where
        ts = replicate (fps * 2) (1 / fromIntegral fps) :: [Double]
        every = length ts `div` 7
        did i = noInput { inUse = i `mod` every == 3 && i < 7 * every, inSwing = if i `mod` every == 3 && i < 7 * every then Just SwingUp else Nothing, inTurn = 0.01 }
        (is, _) = frames ts did

    drawn = and [ let x = plX (gPlayer (glimpse False p old new)) in x >= 10 && x <= 10.05 | (_, p) <- paces ] && abs (at 0.9999 - 10.05) < 1e-3 && abs (at 0 - 10) < 1e-3
         && plYaw (gPlayer (glimpse False (snd (pace 0.001 (0, 0) noInput { inTurn = 0.3 } begin)) old new)) == 0.3
      where
        paces = [ pace (k / 600) (0, 0) noInput begin | k <- [0 .. 9] ]
        at k = plX (gPlayer (glimpse False (snd (pace (k / 60) (0, 0) noInput begin)) old new))
        old = village { gPlayer = (gPlayer village) { plX = 10, plYaw = 0 } }
        new = village { gPlayer = (gPlayer village) { plX = 10.05, plYaw = 0 } }

    talk line n w g = converse line (\_ _ -> True) antics (const ()) (0, 1) w g !! n
    late = Line 60 0 0 0 (0, 0) 2
    lines' = [perfect, late, Line 40 30 0.05 0.05 (0, 0) 3, Line 120 80 0.3 0.2 (0, 0) 4]
    sides t = let (a, b) = tkSides t in [a, b]

    -- Whatever each side holds to be settled is what comes of the things that
    -- both really did, played with no line at all.
    true' w g t = and [ checksum h == checksum (truth !! n) && partedAt (sdPeer s) == Nothing | s <- sides t, let (n, h) = settled (sdPeer s) ]
      where
        truth = map snd (iterate (\((n, v), h) -> let h' = stepAll v stepTime (M.fromList [ (k, sdDid s IM.! n) | (k, s) <- zip [0 ..] (sides t) ]) h in ((n + 1, worldFor v h'), h')) ((0 :: Int, worldFor w g), g))

    cut = stuck == [True, True] && all (<= 100 + window + 8) (at 215) && all (> 100) (at 215) && all (> 400) (at 600) && true' world village (ts !! 600)
      where
        ts = converse late { lnCut = (100, 220) } (\_ _ -> True) antics (const ()) (0, 1) world village
        at n = map (played . sdPeer) (sides (ts !! n))
        stuck = [ a == b | (a, b) <- zip (at 180) (at 215) ]

    -- One reads the offer of a job, and takes it after half a second.
    opened = and [ [ fmap jbState (gJob g) | (_, g) <- now ] == [Just Underway, Just Underway] && [ wSpec w == wSpec world | (w, _) <- now ] == [False, False] && true' world start t
                 | let t = converse late (\_ _ -> True) act (const ()) (0, 1) world start !! 200, let now = map (present . sdPeer) (sides t) ]
      where
        start = as 1 (\g -> g { gScreen = Talk "" "" (Just JobOffer) }) village { gQuest = Rewarded }
        act 1 n s w g | n < 60 = (s, noInput { inChoice = if n == 30 then Just 1 else Nothing })
                      | otherwise = antics 1 n s w g
        act k n s w g = antics k n s w g

    noticed = map partedAt (go (130 :: Int) (linked 0 world village) (linked 1 world village { gRolls = 5 })) == [Just 0, Just 0]
      where go 0 a b = [a, b]
            go n a b = let a' = snd (play noInput a); b' = snd (play noInput b) in go (n - 1) (receive [packet b'] a') (receive [packet a'] b')

    as k f g = seenBy (gSelf g) (f (seenBy k g))
    head' xs = case xs of x : _ -> x; [] -> error "linked: nothing there"
    start0 = (newGame world 11) { gScreen = Playing }
    -- With everything that enchanters sell between them.
    two g = join 1 (decked [LongStep, LastBreath] Flame (gPlayer start0)) g { gPlayer = decked [Feather, Bulwark] Riposte (gPlayer g) }
    decked rs e p = p { plRings = rs, plWorn = rs, plCharms = M.singleton (plWeapon p) (Charm e (enchantCharge e)) }
    put x z g = g { gArea = Wilds, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = groundOf (wWilds world) x z } }
    inside w g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z, plYaw = yaw, plHealth = 200, plMaxHealth = 200 } } where ((x, y, z), yaw) = lvStart (wCrypt w)
    village = as 1 (put 258 246) (put 256 244 (two start0))
    -- In the village, on a road at night, fighting in a crypt, and one of each.
    outings = [ (world, village), (world, two (put 256 345 start0 { gClock = 22 * 60 })), (deep, two (among 4)), (deep, as 1 (put 300 330) (two (among 9))) ]
    job = start0 { gQuest = Rewarded, gJob = Just (jobOnOffer start0 { gQuest = Rewarded }) { jbSeed = 107, jbSite = 1, jbTier = 3, jbGoal = Fetch, jbState = Underway } }
    deep = worldFor world job
    among n = (inside deep job) { gMobs = M.insert Crypt (mobsIn (wSpec deep) (wCrypt deep)) (gMobs job) }
      `at'` head' (drop n [ q | (_, q) <- lvSpawns (wCrypt deep) ])
    at' g (x, y, z) = g { gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z } }

    -- Somebody doing something at random at every step.
    antics k n s _ g = (s, i)
      where
        i | gScreen g /= Playing = noInput { inUse = r 20 < 0.1, inSpell = r 23 < 0.1, inChoice = if r 21 < 0.1 then Just (1 + floor (r 22 * 4)) else Nothing }
          | otherwise = noInput { inForward = if q 1 < 0.8 then 1 else -1, inStrafe = q 2 * 2 - 1, inTurn = (q 3 - 0.5) * 0.1, inRun = q 4 < 0.5, inJump = r 5 < 0.02, inUse = r 6 < 0.05, inCast = r 7 < 0.03, inSpell = r 8 < 0.01
                                , inBlink = r 9 < 0.02, inSwing = if r 10 < 0.05 then Just SwingLeft else Nothing, inGuard = q 11 < 0.3, inMap = r 12 < 0.003, inInventory = r 13 < 0.003 }
        r = hash (31 * k + 7) n; q = hash (31 * k + 7) (n `div` 20)
