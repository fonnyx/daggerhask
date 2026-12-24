-- | What creatures do: hunt, strike, flee and wander, and where they turn up.
module Daggerhask.Game.Monsters
  ( wolvesBold, gather, prowl, lairsBehind, moveMobs
  ) where

import Data.List (partition, sortOn)

import Daggerhask.Game.Combat
import Daggerhask.Game.Creatures
import Daggerhask.Game.Magic
import Daggerhask.Game.Setting
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Overworld (folkOf)
import Daggerhask.Province
import Daggerhask.Route (Spot (..), route)
import Daggerhask.Sprites (Look (..))
import Daggerhask.World

-- | Wolves hunt outdoors at night, and keep away from the village.
wolvesBold :: Game -> Bool
wolvesBold g = isNight g && gArea g == Wilds && not (nearVillage (plX p) (plZ p)) where p = gPlayer g

-- | Coming up to another settlement, meet its people. Those of the last one
-- are forgotten, but wolves on the player's trail are not.
gather :: Game -> Game
gather g
  | gArea g /= Wilds || tnId t == gTown g || d > townRadius (tnKind t) + 120 = g
  | otherwise = setMobs (folk ++ [ m | m <- mobsHere g, mbLook m == LWolf ]) g { gTown = tnId t }
  where
    p = gPlayer g
    (t, d) = townNear (plX p) (plZ p)
    folk = [ Mob l x (groundAt x z) z (maxHealthOf l) (hash 3 i 0) 0 False [] Calm | (i, (l, x, z)) <- zip [0 ..] (folkOf t) ]

-- | Now and then a wolf pack picks up the player's trail, given the time
-- before this step. A pack left far behind is forgotten.
prowl :: World -> Double -> Game -> Game
prowl world before g
  | gArea g /= Wilds = g
  | not (null wolves) = if all far wolves then setMobs others g else g
  | not (wolvesBold g) || beat before == beat (gClock g) = g
  | r1 < 0.25 && length lairs >= 2 = setMobs (others ++ take (if r3 < 0.5 then 2 else 3) lairs) g3
  | otherwise = g1
  where
    p = gPlayer g
    (wolves, others) = partition ((== LWolf) . mbLook) (mobsHere g)
    far m = distTo p (mobAt m) > 60
    beat t = floor (t / 5) :: Int  -- every 25 seconds of play
    (r1, g1) = roll g; (r2, g2) = roll g1; (r3, g3) = roll g2
    lairs = lairsBehind world r2 g

-- | Places for a pack to come from: behind the player, a few metres apart.
lairsBehind :: World -> Float -> Game -> [Mob]
lairsBehind world r g = [ Mob LWolf x y z (maxHealthOf LWolf) 0 0 False [] Hunting | k <- [0 .. 7]
            , let a = plYaw p + pi + (r - 0.5) * 1.5 + (k - 3.5) * 0.14, let x = plX p + 24 * sin a, let z = plZ p + 24 * cos a, let y = groundOf (wWilds world) x z
            , not (nearVillage x z), not (blockedAt world g x y z), null (lvObstacles (wWilds world) x z) ]
  where p = gPlayer g

moveMobs :: World -> Float -> Game -> Game
moveMobs world dt g0 = foldl act g0 (zip [0 ..] (mobsHere g0))
  where
    act g (i, m0)
      -- The dead only finish falling. One may have been raised this turn.
      | mbState m0 == Dead = if mbAnim m0 > 1 then g else setMobs [ if j == i then o { mbAnim = mbAnim o + dt } else o | (j, o) <- zip [0 ..] (mobsHere g) ] g
      | d > 60 = g
      | Frozen t <- mbState m0 = put m0 { mbState = if t > dt then Frozen (t - dt) else Hunting, mbPath = [] } g
      | l == LWolf && not (wolvesBold g) = put (flee m { mbState = Calm }) g
      | hostile l = hunt
      | otherwise = wander
      where
        -- An earlier mob's turn never changes this one, so m0 is current. The
        -- exception is being raised from the dead, and then this turn is lost.
        l = mbLook m0
        m = m0 { mbAnim = mbAnim m0 + dt }
        p = gPlayer g
        d = distTo p (mobAt m)
        lv = level world (gArea g)
        put q = setMobs [ if j == i then q else o | (j, o) <- zip [0 :: Int ..] (mobsHere g) ]
        sees = d < 15 && sightline world g (headAt (mobAt m)) (headAt (playerAt p))
        levelWith = abs (mbY m - plY p) < 1.6
        -- Wraiths drift over water.
        walk yaw pace q = let speed = if mbLook q == LWraith then pace else pace * wading world g (mobAt q) in stride yaw speed q
        stride yaw speed q =
          let to = slide world g mobRadius warily (mbY q) (mbX q, mbZ q) (sin yaw * speed * dt, cos yaw * speed * dt)
              crowded (x, z) = or [ mbState o /= Dead && (mbX o - x) ^ (2 :: Int) + (mbZ o - z) ^ (2 :: Int) < 0.5 && not (storeysApart (mbY o) (mbY q))
                                  | (j, o) <- zip [0 ..] (mobsHere g), j /= i ]
              (x', z') = if crowded to && not (crowded (mbX q, mbZ q)) then (mbX q, mbZ q) else to
          in q { mbX = x', mbY = footing world g (mbY q) x' z', mbZ = z', mbYaw = yaw }
        -- Straight away from the player.
        flee = veer (toPlayer + pi)
        -- One way, or aside if something is there.
        veer yaw q = case [ q' | a <- [0, 0.8, -0.8, 1.6, -1.6], let q' = walk (yaw + a) (speedOf l) q
                      , abs (mbX q' - mbX q) + abs (mbZ q' - mbZ q) > 0.3 * speedOf l * dt ] of
          (q' : _) -> q'
          [] -> q
        -- Towards the player, or some way along if it is far to walk, round
        -- whatever is in the way. The route is looked
        -- up again every so often, as everyone moves, and whenever it runs out.
        -- Creatures take turns at it, to spread the work.
        chase = case way of
          (x, z) : _ -> walk (atan2 (x - mbX m) (z - mbZ m)) (min (speedOf l) (distFrom (x, z) / dt)) m { mbPath = way }
          [] -> walk toPlayer (speedOf l) m { mbPath = [] }
          where
            way | fracOf (mbAnim m / routeEvery + 0.38 * fromIntegral i) < dt / routeEvery || null left && not (null (mbPath m)) =
                    if aim == playerAt p then route spotsAt (\q -> sightline world g (headAt q) (headAt (playerAt p))) (mobAt m) aim
                      else case route spotsAt (const True) (mobAt m) aim of [] -> [(ax, az)]; ps -> ps
                | otherwise = left
            aim@(ax, _, az) | sees && not (storeysApart (mbY m) (plY p)) = playerAt p
                            | otherwise = lvWay lv (\j -> doorOpenness g j < 0.6) (mobAt m) (playerAt p)
            left = dropWhile ((< 0.05) . distFrom) (mbPath m)
        distFrom (x, z) = sqrt ((mbX m - x) ^ (2 :: Int) + (mbZ m - z) ^ (2 :: Int))
        spotsAt x z
          | or [ lvDeep lv a b | (a, b) <- underBody mobRadius x z ] = []
          | otherwise =
              [ Spot stand least most [ c | c@(a, b, near) <- [ (obX o, obZ o, obRadius o + mobRadius) | o <- lvObstacles lv x z ] ++ [ (mbX o, mbZ o, 0.72) | o <- others, not (storeysApart (mbY o) stand) ], abs (a - x) < near + 1, abs (b - z) < near + 1 ]
              | y <- lvFloors lv x z, Just (least, stand, most) <- [underfoot world g mobRadius warily (x, y, z)] ]
        -- A little more room than 'walk' insists on. Those on the move will be
        -- elsewhere by the time this one gets there, unless they are close.
        others = [ o | (j, o) <- zip [0 ..] (mobsHere g), j /= i, mbState o /= Dead, mbState o /= Hunting || distFrom (mbX o, mbZ o) < 3 ]
        toPlayer = atan2 (plX p - mbX m) (plZ p - mbZ m)
        hunt = case mbState m of
          Calm | l == LMimic -> put (if d < 1.8 && levelWith && sees then m { mbState = Winding 0.35 } else m) g  -- sprung, so quicker than its later blows
               | sees && d < 12 -> put m { mbState = Hunting } g
               | otherwise -> put m { mbAnim = mbAnim m0 } g
          Hunting
            | l == LWolf && d <= 40 && not myTurn -> put (veer circling m) g
            | l == LCaller && fracOf (mbAnim m / 6) < dt / 6 && not (null bodies) -> put m { mbState = Winding riteTime } g
            | d < 1.9 && levelWith && sees -> put m { mbState = Winding (windUp l) } g
            | l == LLich && sees && maybe False (\t -> t >= 0 && t < dt) (casting d m) -> put m g { gShots = hex : gShots g }
            | d > (if l == LWolf then 40 else 26) -> put m { mbState = Calm } g
            | l == LCaller && sees && d < 9 -> put (if chanting d m then m else flee m) g
            | d < 1.3 -> put m g
            | otherwise -> put chase g
          Winding t
            | t > dt -> put m { mbState = Winding (t - dt) } g
            | l == LCaller, (j, _) : _ <- bodies -> raise j (put m { mbState = Striking 0.5 } g)
            -- Timing comes before luck, so that no dodge wastes a good block.
            | d < 2.4 && levelWith && block == TimedBlock -> say (if l == LIronbound then "You turn the blow aside, and its visor drops open." else "You turn the blow aside.") (jolt 2 (put spent { mbState = Reeling reelTime } g))
            | d < 2.4 && levelWith ->
                let (r1, g1) = roll (put spent { mbState = Striking (if l == LWolf then 0.4 + wolfRetreat else 0.5) } g); (r2, g2) = roll g1
                    meet = if block == HeldBlock then takeOnGuard (guardLets (plWeapon p)) else hurtPlayer
                in if r1 < 0.78 - plAthletics p / 300 then sap (meet (damageOf l * drunk * menace g * (0.5 + r2)) g2) else say "You dodge the blow." g2
            | otherwise -> put spent { mbState = Striking 0.4 } g
          Striking t
            | l == LWolf && t > dt && t < wolfRetreat -> put (flee m { mbState = Striking (t - dt) }) g
            | t > dt -> put m { mbState = Striking (t - dt) } g
            | otherwise -> put m { mbState = Hunting } g
          -- Stumbling back a step first, though not out of reach.
          Reeling t
            | t > dt -> put (if t > reelTime - 0.25 then (walk (toPlayer + pi) 1 m) { mbYaw = mbYaw m } else m) { mbState = Reeling (t - dt) } g
            | otherwise -> put m { mbState = Hunting } g
          _ -> g  -- the frozen and the dead were dealt with above
        block = guardAgainst (mbX m) (mbZ m) g
        -- An ironbound puts what it drank into its next blow, landed or not.
        spent = m { mbCharged = False }
        drunk = if mbCharged m then 1.5 else 1
        -- A wraith's touch drains magicka.
        sap | l == LWraith = say "The wraith's touch drains your magicka." . onPlayer (\q -> q { plMagicka = max 0 (plMagicka q - 12) })
            | otherwise = id
        -- The pack takes turns to lunge, with a pause after everyone has had
        -- one. The rest circle leftwards, the way their sprites face.
        pack = [ j | (j, o) <- zip [0 ..] (mobsHere g), mbLook o == LWolf, mbState o `notElem` [Calm, Dead] ]
        myTurn = take 1 (drop (floor (gClock g / 0.4) `mod` (length pack + 1)) pack) == [i]
        circling = toPlayer + pi / 2 + max (-1.5) (min 1.5 ((5 - d) * 0.6))
        -- Fallen servants a gravecaller can reach, nearest first. The first
        -- creature in a crypt is a job's quarry, and stays dead.
        bodies = sortOn (\(_, o) -> apart o)
          [ (j, o) | (j, o) <- zip [0 :: Int ..] (mobsHere g), j > 0, mbState o == Dead, mbLook o `elem` [LSkeleton, LGhoul]
          , apart o < 12, sightline world g (headAt (mobAt m)) (headAt (mobAt o)) ]
        apart o = between (mobAt o) (mobAt m)
        raise j h = say "The gravecaller raises the dead!"
          (setMobs [ if k == j then o { mbState = Hunting, mbHealth = 0.5 * maxHealthOf (mbLook o) } else o | (k, o) <- zip [0 ..] (mobsHere h) ] h)
        hex = let k = 8 / max 0.1 d; y = mbY m + 1.5
              in Shot (mbX m) y (mbZ m) ((plX p - mbX m) * k) ((plY p + 1.3 - y) * k) ((plZ p - mbZ m) * k) shotLife Firebolt False
        wander
          | l == LElder || gArea g /= Wilds || d < 3 = put m { mbAnim = 0 } g
          | otherwise =
              -- Pick a new heading every few seconds; stand still a third of the time.
              let beat = ffloor (mbAnim m / 4) + i * 57
                  yaw = hash 881 beat i * 2 * pi
                  town = townAt (gTown g)
                  (hx, hz) = halfExtent (tnKind town)
                  home' = atan2 (tnX town - mbX m) (tnZ town - mbZ m)
                  far = abs (mbX m - tnX town) > hx - 10 || abs (mbZ m - tnZ town) > hz + 2
              in if hash 882 beat i < 0.33 then put m g else put (walk (if far then home' else yaw) (speedOf l) m) g

-- | How far a creature's body reaches from its middle, for walls and props.
mobRadius :: Float
mobRadius = 0.35

-- | Seconds between looks for a way round to the player.
routeEvery :: Float
routeEvery = 0.3
