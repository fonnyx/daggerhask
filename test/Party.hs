-- | Checks on several players in one game.
module Party (partyTests) where

import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V

import Daggerhask.Cues
import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Interior (Room (..), roomBehind)
import Daggerhask.Noise (hash)
import Daggerhask.Overworld (arrival, folkOf)
import Daggerhask.Province
import Daggerhask.Save
import Daggerhask.Sound (Cue (..), Sound (..))
import Daggerhask.Sprites (Look (..), SwingDir (..))
import Daggerhask.World

partyTests :: World -> [(String, Bool)]
partyTests world =
  [ ("party: a game goes the same whoever's view it is taken from", and
      [ and [ seenBy k (stepAll w 0.04 is (seenBy j g)) == seenBy k h | j <- party g, k <- party g ] && wellNumbered h
      | (w, g0) <- outings, (is, g, h) <- playedOut 300 w g0 ]
      -- Above all when everyone draws random numbers at once.
      && and [ seenBy k (brawl j) == seenBy k (brawl 0) | j <- [0, 1], k <- [0, 1] ] && meLog (members (brawl 0) M.! 0) /= meLog (members (brawl 0) M.! 1))
  , ("party: a fellow doing nothing elsewhere changes nothing", and
      [ alone (last (hs accompanied)) == last (hs (alone accompanied)) && gClock (last (hs accompanied)) > gClock accompanied + 1
      | n <- [1 .. 6], let (w, g0) = delving (3 * n) n, let accompanied = away (join 1 fresh g0)
      , let hs g = take 250 (iterate (\h -> step w 0.04 (steady n h) h) g) ])
  , ("party: nobody ends up in a wall, and all sorts of things happen", and
      [ and [ sound w h k | k <- party h ] | (w, g0) <- outings, (_, _, h) <- playedOut 500 w g0 ])
  , ("party: menus stop time for someone alone, but not for others", menus)
  , ("party: monsters go for whoever is nearer, and see a blow through", prey)
  , ("party: a monster asleep notices whoever it can see", noticing)
  , ("party: each one's blows, bolts and blocks are their own", ownDoings)
  , ("party: a bolt finds its mark after whoever threw it has left", farBolt)
  , ("party: spikes hurt whoever is over them, and once", spiked)
  , ("party: the fallen are left alone, and the others go on until none is left", falling)
  , ("party: a friend who holds still beside the fallen gets them up", helping)
  , ("party: whoever falls in a doorway can still be helped up", inTheWay)
  , ("party: moving, fighting, a blow or distance keeps them down", hindered)
  , ("party: what is found and paid goes to everyone in full", sharing)
  , ("party: monsters hold out longer against two, if both are there and standing", tougher)
  , ("party: sleep and journeys wait until everyone wants them", agreeing)
  , ("party: a journey takes everyone, and nobody from far off", journeys)
  , ("party: no new job while someone is still in the last crypt", newJobs)
  , ("party: what is found and done is told to all", tidings)
  , ("party: settlements and rooms keep their people while anyone is there", places)
  , ("party: wolves come no more often for more people, and lose interest in none", packs)
  , ("party: each one's enchantments and ripostes are their own", ownCharms)
  , ("party: a ring of Feather spares only its wearer", feathered)
  , ("party: Last Breath saves only its wearer, and is heard by the others", lastBreaths)
  , ("party: an enchanter serves everyone out of their own purse", enchanting)
  , ("party: time goes on for others while someone changes rings", ringing)
  , ("party: there is music for as long as someone stands", music)
  , ("party: games saved together before there were enchantments still load", oldTogether)
  , ("party: is saved and loaded whole", and [ readSave (show h) == Just h | (w, g0) <- outings, (_, _, h) <- take 1 (reverse (playedOut 200 w g0)) ])
  ]
  where
    start = (newGame world 11) { gScreen = Playing }
    seasoned = start { gQuest = Rewarded }
    fresh = gPlayer start
    alone g = g { gFellows = M.empty }
    tell k = M.singleton k
    run w n is g = iterate (stepAll w 0.05 is) g !! n
    said k s g = any ((== s) . snd) (meLog (members g M.! k))
    hurts k g h = plHealth (mePlayer (members h M.! k)) < plHealth (mePlayer (members g M.! k))
    at (x, z) g = g { gArea = Wilds, gPlayer = (gPlayer g) { plX = x, plZ = z, plY = groundOf (wWilds world) x z } }
    as k f g = seenBy (gSelf g) (f (seenBy k g))
    away = as 1 (enter (tavern (townAt 0)) . (\g -> g { gArea = Wilds }))
    tavern t = head' [ (ptX q, ptZ q) | q <- lvPortals (wWilds world), ptService q == Tavern, tnId (fst (townNear (ptX q) (ptZ q))) == tnId t ]
    head' xs = case xs of x : _ -> x; [] -> error "party: nothing there"

    -- Through a door on the surface, by using it. The others wait.
    enter (x, z) g = step world 0.01 noInput { inUse = True } (at (ox, oz) g) { gScreen = Playing, gPlayer = (gPlayer (at (ox, oz) g)) { plYaw = atan2 (x - ox) (z - oz) } }
      where (ox, oz, _) = maybe (x, z, 0) rmOutside (roomBehind x z)

    -- Three people at once: in one crypt, on a road at night, and in three places.
    outings = [ (w, three g) | n <- [1, 2], let (w, g) = delving (7 * n) n ]
           ++ [ (world, three (at (256, 345) start { gClock = 22 * 60 })), (fst (delving 5 1), away (join 2 fresh (at (300, 330) (join 1 fresh (snd (delving 5 1)))))) ]
    three g = join 5 (decked [Feather, LastBreath] Reaping fresh) (join 1 (decked [LongStep, Bulwark] Flame fresh) g { gPlayer = decked [LastBreath, Bulwark] Riposte (gPlayer g) })
    decked rs e p = p { plRings = rs, plWorn = rs, plCharms = M.singleton (plWeapon p) (Charm e (enchantCharge e)) }

    delving n k = (w, (inside w g) { gMobs = M.insert Crypt (mobsIn (wSpec w) (wCrypt w)) (gMobs g), gItems = M.insert Crypt [ Item l x y z | (l, (x, y, z)) <- lvLoot (wCrypt w) ] (gItems g) })
      where g = seasoned { gJob = Just (jobOnOffer seasoned) { jbSeed = 100 + n, jbSite = 1, jbTier = k, jbGoal = Fetch, jbState = Underway } }
            w = worldFor world g
    inside w g = g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z, plYaw = yaw } } where ((x, y, z), yaw) = lvStart (wCrypt w)

    -- Everyone doing something at random at every step, and dying only seldom.
    playedOut :: Int -> World -> Game -> [(M.Map Int Input, Game, Game)]
    playedOut n w0 g0 = go 0 w0 g0
      where go k w g | k >= n = []
                     | otherwise = let is = M.fromList [ (j, antics (31 * j + 7) k (seenBy j g)) | j <- party g ]; h = stepAll w 0.04 is g in (is, g, h) : go (k + 1) (worldFor w h) h
    antics n k g
      | gScreen g /= Playing = noInput { inUse = r 20 < 0.1, inSpell = r 23 < 0.2, inChoice = if r 21 < 0.3 then Just (1 + floor (r 22 * 4)) else Nothing }
      | otherwise = noInput { inForward = if q 1 < 0.8 then 1 else -1, inStrafe = q 2 * 2 - 1, inTurn = (q 3 - 0.5) * 0.2, inRun = q 4 < 0.5, inJump = q 5 < 0.2, inUse = r 6 < 0.1, inCast = r 7 < 0.08, inSpell = r 8 < 0.02
                            , inBlink = r 9 < 0.05, inSwing = if q 10 < 0.3 then Just SwingLeft else Nothing, inGuard = q 11 < 0.3, inMap = r 12 < 0.01, inTravel = r 13 < 0.01, inInventory = r 14 < 0.01 }
      where r = hash n k; q = hash n (k `div` 12)
    steady n g = (antics n (round (gClock g * 1000)) g) { inMap = False, inTravel = False, inUse = False, inInventory = False }

    sound w g k = not (lvSolid lv (plX p) (plY p + 1) (plZ p)) && plY p >= lvFloor lv (plX p) (plY p) (plZ p) - 0.7
      where h = seenBy k g; p = gPlayer h; lv = level w (gArea h)
    wellNumbered g = and [ length (nub ids) == length ids | ms <- M.elems (gMobs g), let ids = map mbId ms ]

    -- Two in the story's crypt, one ahead of the other, and one monster.
    crypt = inside world start
    here' = gPlayer crypt
    pair dz = as 1 (\g -> g { gPlayer = (gPlayer g) { plZ = plZ here' + dz, plHealth = 500, plMaxHealth = 500 } }) (join 1 fresh crypt { gPlayer = here' { plHealth = 500, plMaxHealth = 500 }, gMobs = M.empty })
    mob l dz st = Mob l (plX here') (lvFloor (wCrypt world) (plX here') 1000 (plZ here' + dz)) (plZ here' + dz) 500 0 0 False [] 9 nobody st
    with ms g = g { gMobs = M.insert Crypt ms (gMobs g) }
    only g = head' (M.findWithDefault [] Crypt (gMobs g))

    menus = gClock (stepped (tell 0 noInput { inMap = True }) solo) == gClock solo && gClock (stepped M.empty open) > gClock open && gScreen (stepped M.empty open) == Automap 0
        && stepped M.empty bothOpen == bothOpen
        -- Whoever is reading stands still, whatever keys they press.
        && gPlayer' 0 (stepped (tell 0 noInput { inForward = 1 }) open) == gPlayer' 0 (stepped M.empty open)
      where
        solo = with [] crypt
        stepped = stepAll world 0.05
        open = (pair 1) { gScreen = Automap 0 }
        bothOpen = as 1 (\g -> g { gScreen = Sheet }) open
        gPlayer' k g = let p = mePlayer (members g M.! k) in (plX p, plZ p)

    prey = mbPrey (only (run world 1 M.empty (with [mob LGhoul 3 Hunting] (pair 2)))) == 1
        && mbPrey (only (run world 1 M.empty (with [mob LGhoul 3 Hunting] (pair (-1))))) == 0
        -- One that has begun on somebody is not put off by a nearer one.
        && hurts 0 blow (run world 12 M.empty blow) && not (hurts 1 blow (run world 12 M.empty blow))
        -- Nor does it dither between two at much the same distance.
        && mbPrey (only (run world 1 M.empty (with [(mob LGhoul 5 Hunting) { mbPrey = 0 }] (pair 0.5)))) == 0
      where blow = with [(mob LGhoul 1.6 (Winding 0.3)) { mbPrey = 0 }] (pair 1)

    -- A door's width apart, on either side of a shut one.
    noticing = and [ [ mbState (only (run w 1 M.empty g)) | near <- [False, True], let g = beside near ] == [Hunting, Hunting]
                   | (w, d) <- take 3 doors, let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
                   , let spot s = (dX d + s * ox, dY d, dZ d + s * oz)
                   , let put s g = let (x, y, z) = spot s in g { gArea = Crypt, gPlayer = (gPlayer g) { plX = x, plY = y, plZ = z } }
                   , let ghoul = let (x, y, z) = spot 1.4 in (mob LGhoul 0 Calm) { mbX = x, mbY = y, mbZ = z }
                   -- One is behind the door but nearer; the other in plain view.
                   , let beside flipped = with [ghoul] ((if flipped then as 1 (put (-0.8)) . put 3.7 else as 1 (put 3.7) . put (-0.8)) (join 1 fresh start)) ]
      where doors = [ (world, d) | d <- V.toList (lvDoors (wCrypt world)), Hinged <- [dMake d], let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
                                 , and [ not (lvSolid (wCrypt world) (dX d + s * ox) (dY d + 1) (dZ d + s * oz)) | s <- [-0.8, 0.5, 1.4, 2.5, 3.7] ] ]

    -- Both swinging at the same monster from the same place, in one another's view.
    brawl j = run world 60 (M.fromList [ (k, noInput { inSwing = Just SwingDown }) | k <- [0, 1] ]) (seenBy j (with [mob LIronbound 2 (Striking 999)] (as 1 ahead (ahead (pair 0)))))
      where ahead g = g { gPlayer = (gPlayer g) { plYaw = 0 } }

    ownDoings = skills 1 swung /= skills 1 g && skills 0 swung == skills 0 g
        && map shFrom (gShots (stepAll world 0.01 (tell 1 noInput { inCast = True }) (pair 1))) == [1]
        && gdUp (gGuard (seenBy 1 raised)) /= Nothing && gdUp (gGuard raised) == Nothing
      where
        g = with [mob LGhoul 2.5 (Striking 999)] (as 1 (\h -> h { gPlayer = (gPlayer h) { plSlashing = 90, plYaw = 0 } }) (pair 1))
        swung = run world 40 (tell 1 noInput { inSwing = Just SwingDown }) g
        raised = run world 2 (tell 1 noInput { inGuard = True }) g
        skills k h = let p = mePlayer (members h M.! k) in (plSlashing p, plDestruction p)

    -- The bolt keeps the skill it was thrown with, and teaches the thrower.
    farBolt = mbHealth (only end) < 500 && plDestruction (gPlayer (seenBy 1 end)) > plDestruction fresh && plDestruction (gPlayer end) == plDestruction fresh && null (gShots end)
        && null (gShots (step world 0.01 noInput (as 1 leave (alone' flying))))
      where
        flying = stepAll world 0.01 (tell 1 noInput { inCast = True }) (with [mob LGhoul 6 (Striking 999)] (as 1 (\h -> h { gPlayer = (gPlayer h) { plYaw = 0 } }) (pair 0.5)))
        leave g = enter' g
        end = run world 30 M.empty (as 1 leave flying)
        -- Out by the way in.
        enter' g = seenBy 1 (step world 0.01 noInput { inUse = True } (facingGate g))
        facingGate g = let q = head' [ o | o <- lvPortals (wCrypt world), ptService o == LeaveCrypt ]; p = gPlayer g in g { gPlayer = p { plX = ptX q, plZ = ptZ q + 0.3, plY = lvFloor (wCrypt world) (ptX q) (ptY q) (ptZ q + 0.3), plYaw = pi } }
        -- With the other one gone first, nothing is left flying in there.
        alone' g = g { gArea = Wilds }

    spiked = not (null trapped) && and
      [ [ hurts k g h | k <- [0, 1, 2] ] == [False, True, True] && length (filter (== "Spikes shoot up from the floor!") (map snd (meLog (members h M.! 1)))) == 1
      | (w, g) <- take 3 trapped, let h = run w 14 M.empty g ]
      where
        trapped = [ (w, with [] (on 2 0.3 (on 1 (-0.3) (join 2 fresh (join 1 fresh g0)))))
                  | n <- [1 .. 12], let (w, g0) = delving n 9, t <- take 1 [ t | t <- V.toList (lvTraps (wCrypt w)), Spikes <- [tpMake t] ]
                  , let on k o = as k (\g -> g { gPlayer = (gPlayer g) { plX = tpX t + o, plY = tpY t, plZ = tpZ t } }) ]

    falling = gScreen down == Slain && gClock later > gClock down && gPlayer later == gPlayer down && mbPrey (only later) == 1
        && living down == [1] && stepAll world 0.05 M.empty wiped == wiped && map meScreen (M.elems (members wiped)) == [Slain, Slain]
      where
        g = with [mob LGhoul 1.6 Hunting] (pair 4)
        down = stepAll world 0.05 M.empty g { gPlayer = (gPlayer g) { plHealth = 0 } }
        later = run world 20 M.empty down
        wiped = stepAll world 0.05 M.empty (as 1 (\h -> h { gPlayer = (gPlayer h) { plHealth = 0 } }) down)

    -- Someone lying a metre ahead of a friend, or further.
    lying dz = as 1 (\h -> h { gScreen = Slain, gPlayer = (gPlayer h) { plHealth = 0 } }) (ahead' (with [] (pair dz)))
    ahead' g = g { gPlayer = (gPlayer g) { plYaw = 0 } }
    aided = stepAll world 0.05 (tell 0 noInput { inUse = True })
    up g = meScreen (members g M.! 1) == Playing

    helping = focusName world (lying 1) == Just "Help them up" && not (up (run world 55 M.empty begun)) && up done
        && abs (plHealth (mePlayer (members done M.! 1)) - 500 / 3) < 0.1 && gHelping done == Nothing && living done == [0, 1]
        -- Pressing the key all the while neither hurries it nor starts it over.
        && not (up (iterate aided (lying 1) !! 55)) && up (iterate aided (lying 1) !! 65)
        -- It takes no less when seen by whoever lies there.
        && seenBy 0 (run world 65 M.empty (seenBy 1 begun)) == done
      where begun = aided (lying 1); done = run world 65 M.empty begun

    -- The door is nearer to whoever helps than the one lying in it.
    inTheWay = not (null doorways) && and [ focusName world g == Just "Help them up" && up (run world 65 M.empty (aided g)) | g <- doorways ]
      where doorways = [ g | (i, d) <- zip [0 ..] (V.toList (lvDoors (wCrypt world))), Hinged <- [dMake d], let (ox, oz) = if dSpansX d then (0, 1) else (1, 0)
                           , not (lvSolid (wCrypt world) (dX d + 0.9 * ox) (dY d + 1) (dZ d + 0.9 * oz)), not (lvSolid (wCrypt world) (dX d - 0.3 * ox) (dY d + 1) (dZ d - 0.3 * oz))
                           , let put s h = h { gPlayer = (gPlayer h) { plX = dX d + s * ox, plY = dY d, plZ = dZ d + s * oz, plYaw = atan2 (-ox) (-oz) } }
                           , let g = (as 1 (put (-0.3)) (put 0.9 (lying 1))) { gDoors = M.singleton i (DoorState 1 True) } ]

    hindered = up (after noInput) && and [ not (up (after i)) | i <- [noInput { inForward = -1 }, noInput { inStrafe = 1 }, noInput { inGuard = True }, noInput { inSwing = Just SwingDown }, noInput { inJump = True }, noInput { inCast = True }] ]
        && not (up (run world 80 M.empty (with [mob LGhoul 1.6 (Winding 0.3)] (aided (lying 1)))))
        && gHelping (aided (lying 3)) == Nothing
      where after i = run world 80 M.empty (stepAll world 0.05 (tell 0 i) (run world 20 M.empty (aided (lying 1))))

    sharing = found 1 == [25, 25] && found 2 == [25, 25] && potions == [1, 1]
        && gains collected g' == [jbPay job, jbPay job] && gJobsDone collected == gJobsDone g' + 1 && gQuest thanked == Rewarded && gains thanked grateful == [200, 200]
      where
        (w, g0) = delving 4 2
        purses h = [ plGold (mePlayer m) | m <- M.elems (members h) ]
        gains h k = zipWith (-) (purses h) (purses k)
        -- With the other one far away, and then lying dead.
        scattered :: Int -> Game
        scattered 1 = away (join 1 fresh g0)
        scattered _ = as 1 (\h -> h { gScreen = Slain }) (join 1 fresh g0)
        finds l h = let p = gPlayer h in stepAll w 0.01 M.empty h { gItems = M.insert Crypt [Item l (plX p) (plY p) (plZ p)] (gItems h) }
        found n = let h = scattered n in gains (finds (LootGold 25) h) h
        potions = let h = scattered 1; drinks k = [ plPotions (mePlayer m) | m <- M.elems (members k) ] in zipWith (-) (drinks (finds LootPotion h)) (drinks h)
        job = maybe (error "party: no job") id (gJob g0)
        g' = enter (tavern (townAt (jbHome job))) (join 1 fresh g0 { gArea = Wilds, gJob = Just job { jbState = Fulfilled } })
        asked = menu Tavern g'
        collected = stepAll world 0.01 (tell 0 noInput { inChoice = Just (length (takeWhile ((/= "Collect") . take 7 . fst) (choices Tavern asked)) + 1) }) asked
        grateful = join 1 fresh (at (256, 256) start { gQuest = Recovered })
        thanked = head' [ h | n <- [0 .. 40 :: Int], let a = 0.6 * fromIntegral n, let (ex, ez) = elder, let h = stepAll world 0.01 (tell 0 noInput { inUse = True }) (facing' (ex - 1.2 * sin a, ez - 1.2 * cos a) a settledIn), gQuest h == Rewarded ]
        settledIn = stepAll world 0.01 M.empty grateful
        elder = head' [ (mbX m, mbZ m) | m <- M.findWithDefault [] Wilds (gMobs settledIn), mbLook m == LElder ]
        facing' q a h = let v = at q h in v { gPlayer = (gPlayer v) { plYaw = a } }

    -- The same swing by the same person, with the same dice.
    tougher = harmTo alone' > 0 && close (harmTo alone') (harmTo two * grit two) && grit two > 1.2 && grit alone' == 1
        && and [ close (harmTo h) (harmTo alone') && grit h == 1 | h <- [away two, as 1 (\k -> k { gScreen = Slain }) two] ]
      where
        two = ahead' (with [mob LGhoul 2 (Striking 999)] (pair (-1)))
        alone' = alone two
        close a b = abs (a - b) < 0.01 * abs b
        harmTo g = 500 - mbHealth (only (run world 14 (tell 0 noInput { inSwing = Just SwingDown }) g))

    menu s g = g { gScreen = Talk "" "" (Just s) }
    pick k n = stepAll world 0.01 (tell k noInput { inChoice = Just n })
    agreeing = and
      [ gClock one < gClock g + 1 && gold one == [20, 20] && said 1 "One of your party wants to rest until morning." one
      , morning both && gold both == [12, 12] && and [ plHealth (mePlayer m) == plMaxHealth (mePlayer m) && meWish m == Nothing | m <- M.elems (members both) ]
      -- Asking for different things gets neither, nor does leaving in between.
      , gClock (ask 1 2 one) < gClock g + 1
      , gClock (ask 1 1 (as 0 (enter door) one)) < gClock g + 1
      -- The fallen are not waited for, but wake up with the others.
      , morning found && living found == [0, 1] && gArea (seenBy 1 found) == Indoors && gArea lost == Crypt ]
      where
        door = tavern (townAt 0)
        morning h = abs (gClock h - 1440 - 420) < 0.01  -- time goes on for whoever has no menu open
        g = as 1 (enter door) (enter door (join 1 fresh start { gPlayer = fresh { plHealth = 5 } }))
        ask k n h = pick k n (as k (menu Tavern) h)
        one = ask 0 1 g; both = ask 1 1 one
        lost = seenBy 1 (as 1 (\h -> (inside world h) { gScreen = Slain }) g)
        found = ask 0 1 (seenBy 0 lost)
        gold h = [ plGold (mePlayer m) | m <- M.elems (members h) ]

    journeys = near' one == [True, True] && gClock one < gClock g + 1 && gone both && gClock both > gClock g + 5
        && said 0 "The others are too far off to set out with you." (set 0 apart) && not (gone (set 1 (set 0 apart)))
      where
        g = join 1 fresh (at (256, 256) start)
        apart = as 1 (at (256, 320)) g
        set k = stepAll world 0.01 (tell k noInput { inUse = True }) . as k (\h -> h { gScreen = Travel 3 })
        one = set 0 g; both = set 1 one
        (ax, az, _) = arrival (townAt 3)
        near' h = [ dist (mePlayer m) (256, 256) < 5 | m <- M.elems (members h) ]
        gone h = and [ dist (mePlayer m) (ax, az) < 3 | m <- M.elems (members h) ]
    dist p (x, z) = sqrt ((plX p - x) ^ (2 :: Int) + (plZ p - z) ^ (2 :: Int))

    newJobs = fmap jbState (gJob blocked) == fmap jbState (gJob g) && gMobs blocked == gMobs g && fmap jbState (gJob taken) == Just Underway && gMark (seenBy 1 taken) == Nothing && said 1 "You feel your mark fade away." taken
      where
        g = away' (join 1 fresh (snd (delving 4 2)) { gJob = fmap (\j -> j { jbState = Closed }) (gJob (snd (delving 4 2))) })
        away' = enter (tavern (townAt 0)) . (\h -> h { gArea = Wilds })
        blocked = pick 0 1 (menu JobOffer g)
        taken = pick 0 1 (menu JobOffer (as 1 (\h -> (at (256, 256) h) { gMark = Just (Mark Crypt 1 0 1 0 "there") }) g))

    tidings = fmap jbState (gJob got) == Just Fulfilled && and [ any (("You have" ==) . take 8 . snd) (meLog m) | m <- M.elems (members got) ]
      where
        (w, g0) = delving 4 2
        g = away (join 1 fresh g0)
        p = gPlayer g
        got = stepAll w 0.01 M.empty g { gItems = M.insert Crypt [Item LootRelic (plX p) (plY p) (plZ p)] (gItems g) }

    places = homes both == sort [tnId a, tnId b] && folk both == length (folkOf a) + length (folkOf b)
        && homes left == [tnId b] && length (filter ((== LInnkeeper) . mbLook) (M.findWithDefault [] Indoors (gMobs rooms'))) == 2
      where
        (a, b, c) = (townAt 1, townAt 2, townAt 5)
        go k t = let (x, z, _) = arrival t in stepAll world 0.01 M.empty . as k (at (x, z))
        both = go 1 b (go 0 a (join 1 fresh start))
        left = go 0 b (go 0 c both)  -- a while elsewhere, and then to join the other
        homes h = sort (nub [ t | m <- M.findWithDefault [] Wilds (gMobs h), Just t <- [homeOf m] ])
        folk h = length [ () | m <- M.findWithDefault [] Wilds (gMobs h), Just _ <- [homeOf m] ]
        rooms' = as 1 (enter (tavern b)) (enter (tavern a) (join 1 fresh start))

    packs = packs1 > 3 && packs2 > 3 && packs2 < 2 * packs1 && gRolls (night one) == gRolls (night two) && kept
      where
        one = (at (256, 420) start) { gClock = 22 * 60, gMobs = M.empty }
        two = as 1 (at (560, 420)) (join 1 fresh one)
        night g = run world 520 M.empty g { gMobs = M.empty }
        packs1 = count one; packs2 = count two
        -- How many of many waits end with a pack after someone.
        count g = length [ () | n <- [0 .. 39], let h = stepAll world 0.05 M.empty g { gRolls = 7 * n, gClock = 1325 - 0.005 }, any ((== LWolf) . mbLook) (M.findWithDefault [] Wilds (gMobs h)) ] :: Int
        kept = any ((== LWolf) . mbLook) (M.findWithDefault [] Wilds (gMobs (run world 1 M.empty two { gMobs = M.fromList [(Wilds, [(mob LWolf 0 Hunting) { mbX = 565, mbZ = 420, mbY = groundOf (wWilds world) 565 420 }])] })))

    poise k h = mePoise (members h M.! k)
    charges k h = [ (chKind c, chLeft c) | c <- M.elems (plCharms (mePlayer (members h M.! k))) ]
    ownCharms = fst' (charges 0 burnt) < fst' (charges 0 g) && charges 1 burnt == charges 1 g
        && fst' (charges 1 struck) == fst' (charges 1 g) - 1 && poise 1 struck == 0 && charges 0 struck == charges 0 g
        -- What one turns aside is no use to the other.
        && fst' (charges 1 (swinging 1 g { gPoise = 3 })) == fst' (charges 1 g)
        && [ (poise 0 h > 2, poise 1 h > 2) | h <- [turned, knocked] ] == [(False, True), (False, True)]
        -- Nor does it last through being helped up.
        && poise 1 (as 1 (\h -> h { gPoise = 3 }) (lying 1)) == 3 && poise 1 (run world 65 M.empty (aided (as 1 (\h -> h { gPoise = 3 }) (lying 1)))) == 0
      where
        fst' cs = snd (head' cs)
        able e h = h { gPlayer = (decked [] e (gPlayer h)) { plSlashing = 100, plYaw = 0 } }
        g = with [mob LGhoul 2 (Striking 999)] (as 1 (able Riposte) (able Flame (pair 0)))
        swinging k = run world 14 (tell k noInput { inSwing = Just SwingDown })
        burnt = swinging 0 g
        struck = swinging 1 (as 1 (\h -> h { gPoise = 3 }) g)
        ready' = as 1 (\h -> h { gGuard = Guard (Just 0) 0 0, gPlayer = (gPlayer h) { plYaw = 0 } }) (pair 1)
        block = stepAll world 0.05 (tell 1 noInput { inGuard = True })
        turned = block (with [(mob LGhoul 2.4 (Winding 0.01)) { mbPrey = 1 }] ready')
        knocked = block (with [] ready') { gShots = [Shot (plX here') (plY here' + 1.2) (plZ here' + 1.9) 0 0 (-9) 2 False Firebolt nobody Crypt False] }

    -- One stands on the plate, and then another steps on it as well.
    feathered = not (null plates) && and [ clear i (stepAll w 0.05 M.empty (put 1 g)) && not (clear i (stepAll w 0.05 M.empty (put 0 g))) && [ hurts k (both g) (run w 14 M.empty (both g)) | k <- [0, 1] ] == [True, True]
                                         | (w, g, i, put, both) <- take 3 plates ]
      where
        clear i h = M.notMember i (gTraps h)
        plates = [ (w, with [] (as 1 (\h -> h { gPlayer = decked [Feather] Flame (gPlayer h) }) (join 1 fresh g0)), i, put, put 0 . put 1)
                 | n <- [1 .. 12], let (w, g0) = delving n 9, (i, t) <- take 1 [ (i, t) | (i, t) <- zip [0 ..] (V.toList (lvTraps (wCrypt w))), Spikes <- [tpMake t] ]
                 , let put k = as k (\g -> g { gPlayer = (gPlayer g) { plX = tpX t, plY = tpY t, plZ = tpZ t } }) ]

    lastBreaths = living saved == [1] && plDim (at' 1 saved) && abs (plHealth (at' 1 saved) - 250) < 1 && [ mbState m == Hunting | m <- M.findWithDefault [] Crypt (gMobs saved) ] == [False, True]
        && [ any (("Your ring throws" `isPrefixOf`) . snd) (meLog m) | m <- M.elems (members saved) ] == [False, True]
        -- It does so once.
        && null (living (stepAll world 0.05 M.empty (as 1 dying saved)))
        && CastRecall `elem` map cuSound (cuesBetween world g saved) && FireBurst `elem` concat [ map cuSound (cuesBetween world a b) | (a, b) <- zip hits (drop 1 hits) ]
      where
        at' k h = mePlayer (members h M.! k)
        dying h = h { gPlayer = (gPlayer h) { plHealth = 0 } }
        g = with [mob LGhoul 3 Hunting, (mob LGhoul 12 Hunting) { mbId = 8 }] (as 1 (dying . (\h -> h { gPlayer = decked [LastBreath] Flame (gPlayer h) })) (dying (pair 1)))
        saved = stepAll world 0.05 M.empty g
        -- A friend's burning sword is heard as well.
        hits = take 16 (iterate (stepAll world 0.05 (tell 1 noInput { inSwing = Just SwingDown })) (with [mob LGhoul 2 (Striking 999)] (as 1 (\h -> h { gPlayer = (decked [] Flame (gPlayer h)) { plSlashing = 100, plYaw = 0 } }) (pair 0))))

    enchanting = [ gArea (seenBy k g) | k <- [0, 1] ] == [Indoors, Indoors] && length (filter ((== LEnchanter) . mbLook) (M.findWithDefault [] Indoors (gMobs g))) == 1
        && purses bought == [5000 - ringPrice r, 5000 - enchantPrice e] && rings bought == [[r], []] && map (map fst . (`charges` bought)) [0, 1] == [[], [e]]
        -- Nobody can buy with a friend's gold.
        && purses poor == [0, 5000] && rings poor == [[], []]
      where
        city = head' [ t | t <- towns, tnKind t == City ]
        door = head' [ (ptX q, ptZ q) | q <- lvPortals (wWilds world), ptService q == Enchanter, tnId (fst (townNear (ptX q) (ptZ q))) == tnId city ]
        rich = fresh { plGold = 5000 }
        g = as 1 (enter door) (enter door (join 1 rich start { gPlayer = rich }))
        r = head' (ringsSold city); e = head' (enchantsSold city)
        ordered = M.fromList [ (k, noInput { inChoice = Just 1 }) | k <- [0, 1] ]
        bought = stepAll world 0.01 ordered (as 1 (menu EnchantMenu) (menu RingCase g))
        broke h = h { gPlayer = (gPlayer h) { plGold = 0 } }
        poor = pick 0 1 (menu RingCase (broke g))
        purses h = [ plGold (mePlayer m) | m <- M.elems (members h) ]
        rings h = [ plWorn (mePlayer m) | m <- M.elems (members h) ]

    ringing = gClock changed > gClock g && plWorn (gPlayer changed) == [Bulwark] && gScreen changed == Rings && plWorn (gPlayer refused) == [Feather, Bulwark]
      where
        g = with [] (pair 1) { gScreen = Rings, gPlayer = decked [Feather, Bulwark] Flame (gPlayer (pair 1)) }
        changed = pick 0 1 g
        refused = pick 0 1 (with [mob LGhoul 3 Hunting] g)

    music = musicFor world (lying 1) == musicFor world (seenBy 1 (lying 1)) && musicFor world (seenBy 1 (lying 1)) /= Nothing
        && musicFor world (as 0 (\h -> h { gScreen = Slain }) (lying 1)) == Nothing
        && embattled world (seenBy 1 (with [mob LGhoul 3 Hunting] (lying 1)))

    oldTogether = and [ old /= show g && readSave old == Just g | (w, g0) <- take 2 outings, let g = unmagical (stepAll w 0.04 M.empty g0), let old = without "gPoise = 0.0, " (without "mePoise = 0.0, " (without "plCharms = fromList [], plRings = [], plWorn = [], plDim = False, " (show g))) ]
      where
        unmagical g = foldr (\k -> as k (\h -> h { gPlayer = (gPlayer h) { plRings = [], plWorn = [], plCharms = M.empty } })) g (party g)
        without s t | s `isPrefixOf` t = without s (drop (length s) t)
        without s (c : t) = c : without s t
        without _ [] = []
