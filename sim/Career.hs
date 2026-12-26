-- | Whole careers: the story, and then one job after another, with rest,
-- shopping and journeys between them. Whoever dies goes back to when they set out,
-- as a player with a saved game would, and a job that kills them too often is given up.
module Career (Attempt (..), career, Duel (..), duel, shop, settle, menu, pick, knock) where

import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)

import Bot
import Daggerhask.Dungeon
import Daggerhask.Game
import Daggerhask.Noise (hash)
import Daggerhask.Province
import Daggerhask.Sprites (Look (..), Material (..), Weapon, WeaponKind (..), weaponMake)
import Daggerhask.Texture (Theme)
import Daggerhask.World

-- | One go at one job, and how things stood at the end of it. Job 0 is the
-- story.
data Attempt = Attempt
  { atBot :: !Bot, atSeed, atJob, atTry :: !Int
  , atTier :: !Int, atGoal :: !String, atTheme :: !Theme
  , atLevel :: !Int                  -- ^ on setting out
  , atOutcome :: !Outcome
  , atTally :: !Tally
  , atGame :: !Game                  -- ^ afterwards, before any going back
  , atTrips :: !Int                  -- ^ times it left the crypt to recover
  , atGold :: !Int                   -- ^ in hand on setting out, after shopping
  , atSpent :: !Spending             -- ^ on magic since the last attempt
  }

-- | Gold spent on enchantments, rings and upkeep.
type Spending = M.Map String Int

-- | How many deaths a job is worth.
patience :: Int
patience = 5

career :: Bot -> Int -> Int -> [Attempt]
career bot seed jobs = story 1
  where
    -- What a new player could buy with their first few coins.
    fresh = shop bot (newGame world seed) { gScreen = Playing }
    world = buildWorld seed
    luck job try = 1 + floor (hash (seed * 31 + job) (try + 100 * fromEnum (btBuild bot)) (90 + fromEnum (btTalent bot)) * 1e6 :: Float) :: Int

    story try
      | atOutcome a == Done = a : between' 1 (rnGame r)
      -- Someone else sees to it, so that there is work to be had.
      | try >= patience = a : working 1 1 M.empty fresh { gQuest = Rewarded }
      | otherwise = a : story (try + 1)
      where
        (a, r) = attempt bot seed 0 try 0 M.empty fresh (storyRun bot world (newRun (luck 0 try) fresh))

    -- Rest, shop, and see to anything magical before job n.
    between' n g = let (g', spent) = charms bot world (luck n 77) (settle bot g) in working n 1 spent g'

    working n try spent g
      | n > jobs = []
      | atOutcome a == Done = a : between' (n + 1) g'
      | try >= patience = a : working (n + 1) 1 M.empty g { gJobsOffered = gJobsOffered g + 1 }
      | otherwise = a : working n (try + 1) M.empty g
      where
        w0 = worldFor world g
        taken = pick w0 "Take the job" (pick w0 "Ask about work" (menu Tavern g))
        w = worldFor world taken
        (a, r) = attempt bot seed n try (maybe 0 jbTier (gJob taken)) spent taken (jobRun bot w (newRun (luck n try) taken))
        g' = rnGame r

attempt :: Bot -> Int -> Int -> Int -> Int -> Spending -> Game -> (Outcome, Int, Run) -> (Attempt, Run)
attempt bot seed n try tier spent g (o, trips, r) = (a, r)
  where
    a = Attempt { atBot = bot, atSeed = seed, atJob = n, atTry = try, atTier = tier, atGoal = goal, atTheme = themeAt (maybe 0 jbSite (gJob g)), atLevel = charLevel (gPlayer g)
                , atOutcome = o, atTally = rnTally r, atGame = rnGame r, atTrips = trips, atGold = plGold (gPlayer g), atSpent = spent }
    goal = case fmap jbGoal (gJob g) of
      Nothing -> "story"
      Just (Slay l) -> "slay " ++ (if l == LLich then "dead sorcerer" else crName (creature l))
      Just Fetch -> "fetch"; Just (Rescue _) -> "rescue"; Just (Deliver _) -> "deliver"; Just Story -> "story"

slain :: Run -> Bool
slain r = gScreen (rnGame r) == Slain

onGame :: (Game -> Game) -> Run -> Run
onGame f r = r { rnGame = f (rnGame r) }

-- | How many times it will go back into the same crypt.
stamina :: Int
stamina = 6

-- | See the elder, walk up the road to the crypt and bring back the chalice.
storyRun :: Bot -> World -> Run -> (Outcome, Int, Run)
storyRun bot w r0 = go 0 (visitElder r0)
  where
    go trips r1
      | slain inside = (Died, trips, inside)
      | gArea (rnGame inside) /= Crypt = (Lost, trips, inside)
      | otherwise = case delve bot w inside of
          (Done, r) -> let r' = visitElder (walk elder r) in (if slain r' then Died else if gQuest (rnGame r') == Rewarded then Done else Lost, trips, r')
          (Withdrew, r) | trips < stamina, let r' = walk (256, 262) r -> if slain r' then (Died, trips, r') else go (trips + 1) (onGame (settle bot) r')
          (o, r) -> (o, trips, r)
      where inside = let r = walk gate r1 in if slain r then r else onGame (knock w gate) r
    elder = (259, 252)
    gate = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds w), ptService q == EnterCrypt 0 ] of q : _ -> q; [] -> (0, 0)
    -- Someone else may be standing in the way, and stops for
    -- the player, so try from every side until she has listened.
    visitElder r = onGame (ask (300 :: Int) (gQuest (rnGame r))) r
    ask n before g
      | gQuest g' /= before || n == 0 = g'
      | otherwise = ask (n - 1) before (step w tick noInput g')
      where g' = (step w tick noInput { inUse = True } (facing elder (1.2 * sin (fromIntegral n), 1.2 * cos (fromIntegral n)) g)) { gScreen = Playing }
    walk t@(tx, tz) = roam bot w 400 (\g -> far t g < 2.4) (\g ->
      -- Up the middle of the road until level with it.
      let p = gPlayer g; q = if abs (plZ p - tz) > 4 then (256, plZ p + signum (tz - plZ p) * 3) else (tx, tz)
      in noInput { inForward = 1, inTurn = bearing q p })
    far (x, z) g = let p = gPlayer g in sqrt ((plX p - x) ^ (2 :: Int) + (plZ p - z) ^ (2 :: Int))
    bearing (x, z) p = atan2 (x - plX p) (z - plZ p) - plYaw p
    -- Stand beside a point on the surface.
    facing (x, z) (dx, dz) g = g { gScreen = Playing, gPlayer = (gPlayer g) { plX = x + dx, plZ = z + dz, plY = groundOf (wWilds w) (x + dx) (z + dz), plYaw = atan2 (-dx) (-dz) } }

-- | Go in at a crypt's gate, wherever the player was.
knock :: World -> (Float, Float) -> Game -> Game
knock w (x, z) g = step w tick noInput { inUse = True } g { gScreen = Playing, gPlayer = (gPlayer g) { plX = x, plZ = z - 1.5, plY = groundOf (wWilds w) x (z - 1.5), plYaw = 0 } }

jobRun :: Bot -> World -> Run -> (Outcome, Int, Run)
jobRun bot w r0 = case gJob (rnGame r0) of
  Nothing -> (Lost, 0, r0)
  Just j | Deliver i <- jbGoal j -> let r = travel bot w i r0 in if slain r then (Died, 0, r) else paid 0 "Hand over" r
         | otherwise -> go j 0 r0
  where
    go j trips r1
      | slain there = (Died, trips, there)
      | gArea (rnGame inside) /= Crypt = (Lost, trips, inside)
      | otherwise = case delve bot w inside of
          (Done, r) -> let r' = travel bot w (jbHome j) r in if slain r' then (Died, trips, r') else paid trips "Collect your pay" r'
          (Withdrew, r) | trips < stamina, let r' = travel bot w (jbHome j) r -> if slain r' then (Died, trips, r') else go j (trips + 1) (onGame (settle bot) r')
          (o, r) -> (o, trips, r)
      where
        there = travel bot w (length towns) r1
        inside = onGame (knock w gate) there
        gate = case [ (ptX q, ptZ q) | q <- lvPortals (wWilds w), ptService q == EnterCrypt (jbSite j) ] of q : _ -> q; [] -> (0, 0)
    paid trips label r = let r' = onGame (pick w label . menu Tavern) r in (if fmap jbState (gJob (rnGame r')) == Just Closed then Done else Lost, trips, r')

-- | Make a journey by the map, and fight whatever interrupts it.
travel :: Bot -> World -> Int -> Run -> Run
travel bot w i = go (12 :: Int)
  where
    go n r
      | slain r || n == 0 = r
      | gScreen g1 /= Travel i = again
      | d < 120 = onGame (const g { gPlayer = (gPlayer g) { plX = ax, plZ = az, plY = groundOf (wWilds w) ax az } }) r
      | near g2 < 60 = onGame (const g2) r
      | otherwise = go (n - 1) (calm (onGame (const g2) r))
      where
        g = rnGame r
        dest = destinations g !! i
        (ax, az, _) = dsArrive dest
        d = fst (journey g dest)
        g1 = case step w tick noInput { inTravel = True } g of h | Travel _ <- gScreen h -> h { gScreen = Travel i }; h -> h
        g2 = step w tick noInput { inUse = True } g1
        near h = sqrt ((plX (gPlayer h) - ax) ^ (2 :: Int) + (plZ (gPlayer h) - az) ^ (2 :: Int))
        again = go (n - 1) (calm r)
    calm = roam bot w 90 (not . inDanger w) (const noInput)

-- Between jobs ------------------------------------------------------------------

-- | Open a service's menu without walking up to anyone.
menu :: Service -> Game -> Game
menu s g = g { gScreen = Talk "" "" (Just s) }

-- | Pick the menu option that starts with some words, if it is there.
pick :: World -> String -> Game -> Game
pick w label g = case gScreen g of
  Talk _ _ (Just s) | n : _ <- [ i | (i, (t, _)) <- zip [1 ..] (choices s g), label `isPrefixOf` t ] -> step w tick noInput { inChoice = Just n } g
  _ -> g { gScreen = Playing }

-- | Sleep if there is reason to, and spend what there is to spend.
settle :: Bot -> Game -> Game
settle bot g0 = shop bot rested
  where
    w = buildWorld (gSeed g0)
    g = g0 { gScreen = Playing }
    p = gPlayer g
    late = let h = snd (timeOfDay (gClock g)) / 60 in h > 15 || h < 6
    rested | late || plHealth p < 0.9 * plMaxHealth p = (pick w "Rest until morning" (menu Tavern g)) { gScreen = Playing }
           | otherwise = g

-- | Potions first, then the best armour and weapons it can pay for, then more
-- potions once there is nothing else to want.
shop :: Bot -> Game -> Game
shop bot g0 = case wanted of
  Just (s, label) | g' <- (pick w label (menu s g)) { gScreen = Playing }, plGold (gPlayer g') < plGold p -> shop bot g'
  _ -> g
  where
    w = buildWorld (gSeed g0)
    g = g0 { gScreen = Playing }
    p = gPlayer g
    -- Enough left for a bed.
    purse = plGold p - 8
    offers s = [ (cost, label) | (label, _) <- choices s (menu s g), Just cost <- [price label] ]
    price label = case break (== '(') label of (_, '(' : rest) | (n, " gold)") <- span (`elem` ['0' .. '9']) rest, not (null n) -> Just (read n); _ -> Nothing
    potion = listToMaybe [ (Store, l) | plPotions p < stock, (c, l) <- offers Store, "Healing potion" `isPrefixOf` l, c <= purse ]
    stock | null gear = 10
          | otherwise = min 4 (2 + gJobsDone g `div` 3)
    armour = [ (c, (Store, l)) | (c, l) <- offers Store, not ("Healing potion" `isPrefixOf` l) ]
    arms = [ (c, (WeaponRack, l)) | (c, l) <- offers WeaponRack, v <- [minBound .. maxBound], (weaponName v ++ ",") `isPrefixOf` l, useful v ]
    gear = armour ++ arms
    -- The right kind of weapon at once, then whichever is cheapest to better. All-rounders carry one of each kind.
    useful v = kind v `elem` kinds && (snd (weaponMake v) /= Iron || kind v `notElem` map kind (carried p))
    kinds = case btBuild bot of Swords -> [Sword]; Maces -> [Mace]; Daggers -> [Dagger]; Mage -> [Sword]; AllRound -> [Sword, Mace, Dagger]
    kind = fst . weaponMake
    first = [ o | btBuild bot `notElem` [AllRound], all ((`notElem` kinds) . kind) (carried p), o <- cheapest arms ]
    cheapest os = [ o | (c, o) <- take 1 (sorted os), c <= purse ]
    sorted os = [ o | o@(c, _) <- os, all ((>= c) . fst) os ]
    wanted = listToMaybe (first ++ maybe [] pure potion ++ cheapest gear)

-- | See to a ring that has gone dark, and go to enchanters for whatever it
-- wants and can afford, once it has the best of ordinary gear. It goes by the
-- map, wolves and all, and looks for work wherever it ends up. The result also
-- says what was spent on what.
charms :: Bot -> World -> Int -> Game -> (Game, Spending)
charms bot w luck g0 = if btThrifty bot then (g0, M.empty) else go (4 :: Int) (relit, M.fromList [ ("Relighting", paidFor g0 relit) | paidFor g0 relit > 0 ])
  where
    relit = (pick w "Relight Last Breath" (menu Temple g0)) { gScreen = Playing }
    paidFor a b = plGold (gPlayer a) - plGold (gPlayer b)
    go n (g, spent) = case wishes bot g of
      (what, page, label, town) : _ | n > 0, slainOr r || paid <= 0 -> (g, spent)
                                    | n > 0 -> go (n - 1) (bought, M.insertWith (+) what paid spent)
        where
          -- With a longsword or whatever it uses in hand, and not one it has only for some foes.
          r = travel bot w town (newRun (luck + n) (inHand g))
          bought = settle bot ((pick w label (menu page (rnGame r))) { gScreen = Playing })
          paid = paidFor (rnGame r) ((pick w label (menu page (rnGame r))) { gScreen = Playing })
      _ -> (g, spent)
    slainOr r = slain r || gArea (rnGame r) /= Wilds
    inHand g = case [ i | (i, v) <- zip [1 ..] (carried (gPlayer g)), v == mainWeapon bot (gPlayer g) ] of
      i : _ -> (step w tick noInput { inChoice = Just i } g { gScreen = Inventory }) { gScreen = Playing }
      [] -> g

-- | The best that it carries of the kind it mostly uses.
mainWeapon :: Bot -> Player -> Weapon
mainWeapon bot p = case [ v | m <- [Silver, Steel, Iron], v <- carried p, weaponMake v == (kind, m) ] of
  v : _ -> v
  [] -> plWeapon p
  where kind = case btBuild bot of Maces -> Mace; Daggers -> Dagger; _ -> Sword

-- | What it would have from an enchanter next, if it can pay: what that counts
-- as, the page and option to choose, and the nearest place for it.
wishes :: Bot -> Game -> [(String, Service, String, Int)]
wishes bot g = [ (what, page, label, town) | plArmour p == Plate, snd (weaponMake best) == Silver, (what, page, label, price, sold) <- list, price + 100 <= plGold p, town <- take 1 (nearest sold) ]
  where
    p = gPlayer g
    best = mainWeapon bot p
    nearest sold = [ i | (_, i) <- sortOn fst [ ((tnX t - plX p) ^ (2 :: Int) + (tnZ t - plZ p) ^ (2 :: Int), tnId t) | t <- towns, sold t ] ]
    list = [ ("Recharging", Enchanter, "Recharge your", rechargePrice c, hasEnchanter) | Just c <- [charmOn p best], 5 * chLeft c < 2 * enchantCharge (chKind c) ]
      ++ [ ("Enchanting", EnchantMenu, enchantName e, enchantPrice e, (e `elem`) . enchantsSold) | charmOn p best == Nothing ]
      ++ [ ("Rings", RingCase, ringName r, ringPrice r, (r `elem`) . ringsSold) | r <- [LastBreath, second], r `notElem` plRings p ]
    -- Every enchantment goes to as many of each build and talent.
    e = toEnum ((fromEnum (btBuild bot) + fromEnum (btTalent bot)) `mod` 3)
    second | btBuild bot == Mage = LongStep
           | btTalent bot == Dodger = Feather
           | otherwise = Bulwark

-- Duels ---------------------------------------------------------------------------

data Duel = Duel { duWon :: !Bool, duSeconds, duHurt :: !Float }

-- | One creature against a bot of some level, with the skills and gear that it
-- would have, in the first room of a crypt.
duel :: Bot -> Weapon -> Armour -> Float -> Int -> Look -> Int -> Duel
duel bot weapon armour skill tier look n = Duel (alive && beaten) (taSeconds (rnTally r)) (sum (M.elems (taHurt (rnTally r))) / plMaxHealth fit)
  where
    w0 = buildWorld n
    base = (newGame w0 n) { gScreen = Playing, gQuest = Rewarded }
    job = (jobOnOffer base) { jbGoal = Fetch, jbTier = tier, jbSeed = n, jbSite = 1 }
    w = worldFor w0 base { gJob = Just job }
    ((x, y, z), yaw) = lvStart (wCrypt w)
    p0 = gPlayer base
    -- Ten points of skills to a level, as in the game.
    gained = skill - 32
    levels = max 0 (floor (gained * 2 / 10)) :: Int
    fit = p0 { plX = x, plY = y, plZ = z, plYaw = yaw, plWeapon = weapon, plPack = [weapon], plArmour = armour, plPotions = 0
             , plSlashing = skill, plBludgeoning = skill, plStabbing = skill, plDestruction = 28 + gained, plAthletics = 25 + gained / 3
             , plHealth = plMaxHealth p0 + 8 * fromIntegral levels, plMaxHealth = plMaxHealth p0 + 8 * fromIntegral levels
             , plMagicka = plMaxMagicka p0 + 5 * fromIntegral levels, plMaxMagicka = plMaxMagicka p0 + 5 * fromIntegral levels
             , plFatigue = plMaxFatigue p0 + 5 * fromIntegral levels, plMaxFatigue = plMaxFatigue p0 + 5 * fromIntegral levels }
    spot = case [ q | d <- [6, 5, 4, 3], a <- [0, 0.4, -0.4, 0.8, -0.8, 1.2, -1.2], let (qx, qz) = (x + d * sin (yaw + a), z + d * cos (yaw + a)), let q = (qx, lvFloor (wCrypt w) qx y qz, qz)
                    , not (lvSolid (wCrypt w) qx y qz), sightline w base { gArea = Crypt } (headAt (x, y, z)) (headAt q) ] of q : _ -> q; [] -> (x, y, z)
    foe = let (fx, fy, fz) = spot in Mob look fx fy fz (crHealth (creature look) * (1 + 0.12 * fromIntegral tier)) (hash 3 n 0) (yaw + pi) False [] 0 nobody Hunting
    g = base { gArea = Crypt, gJob = Just job, gPlayer = fit, gMobs = M.fromList [(Crypt, [foe])], gItems = M.empty, gRolls = n * 1000 }
    r = skirmish bot w 120 (newRun (n * 7 + 1) g)
    alive = gScreen (rnGame r) /= Slain
    beaten = and [ mbState m == Dead | m <- M.findWithDefault [] Crypt (gMobs (rnGame r)) ]
