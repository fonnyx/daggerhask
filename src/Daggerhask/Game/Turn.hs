-- | A creature's turn to act: what it knows of the player it has its mind on,
-- and the ways it can move.
module Daggerhask.Game.Turn
  ( Turn (..), turnOf, inReach, put, become, walk, veer, flee, chase, toPlayer
  ) where

import Prelude hiding (atan2, cos, sin)
import Daggerhask.Game.Creatures
import Daggerhask.Game.Space
import Daggerhask.Game.State
import Daggerhask.Route (Spot (..), route)
import Daggerhask.Trig (atan2, cos, sin)
import Daggerhask.World

data Turn = Turn
  { tuWorld :: World
  , tuDt :: Float
  , tuGame :: Game        -- ^ after the turns of those before it
  , tuIndex :: Int        -- ^ where it stands among 'mobsHere'
  , tuMob :: Mob          -- ^ itself, with its own clock already moved on
  , tuKind :: Creature
  , tuAway :: Float       -- ^ metres to the player
  , tuSees :: Bool        -- ^ whether it sees the player
  , tuLevel :: Bool       -- ^ whether they stand about as high as each other
  }

turnOf :: World -> Float -> Game -> Int -> Mob -> Turn
turnOf world dt g i m0 = Turn
  { tuWorld = world, tuDt = dt, tuGame = g, tuIndex = i, tuMob = m0 { mbAnim = mbAnim m0 + dt, mbPrey = gSelf g }, tuKind = creature (mbLook m0)
  , tuAway = d
  , tuSees = d < 15 && sightline world g (headAt (mobAt m0)) (headAt (playerAt p))
  , tuLevel = abs (mbY m0 - plY p) < 1.6 }
  where
    p = gPlayer g
    d = distTo p (mobAt m0)

-- | Whether it is near enough to start a blow.
inReach :: Turn -> Bool
inReach t = tuAway t < 1.9 && tuLevel t && tuSees t

-- | End the turn with the creature like this.
put :: Turn -> Mob -> Game -> Game
put t q g = setMobs [ if j == tuIndex t then q else o | (j, o) <- zip [0 ..] (mobsHere g) ] g

-- | End the turn where it stands, in another state.
become :: Turn -> MobState -> Game
become t s = put t (tuMob t) { mbState = s } (tuGame t)

-- | A step one way at so many metres a second, which water slows. Mist drifts
-- over it.
walk :: Turn -> Float -> Float -> Mob -> Mob
walk t yaw pace q = q { mbX = x', mbY = footing world g (mbY q) x' z', mbZ = z', mbYaw = yaw }
  where
    world = tuWorld t; g = tuGame t
    speed = if crBody (tuKind t) == OfMist then pace else pace * wading world g (mobAt q)
    to = slide world g mobRadius warily (mbY q) (mbX q, mbZ q) (sin yaw * speed * tuDt t, cos yaw * speed * tuDt t)
    crowded (x, z) = or [ mbState o /= Dead && (mbX o - x) ^ (2 :: Int) + (mbZ o - z) ^ (2 :: Int) < 0.5 && not (storeysApart (mbY o) (mbY q))
                        | (j, o) <- zip [0 ..] (mobsHere g), j /= tuIndex t ]
    (x', z') = if crowded to && not (crowded (mbX q, mbZ q)) then (mbX q, mbZ q) else to

-- | One way at its own speed, or aside if something is there.
veer :: Turn -> Float -> Mob -> Mob
veer t yaw q = case [ q' | a <- [0, 0.8, -0.8, 1.6, -1.6], let q' = walk t (yaw + a) speed q
                    , abs (mbX q' - mbX q) + abs (mbZ q' - mbZ q) > 0.3 * speed * tuDt t ] of
  (q' : _) -> q'
  [] -> q
  where speed = crSpeed (tuKind t)

-- | Straight away from the player.
flee :: Turn -> Mob -> Mob
flee t = veer t (toPlayer t + pi)

toPlayer :: Turn -> Float
toPlayer t = atan2 (plX p - mbX m) (plZ p - mbZ m) where p = gPlayer (tuGame t); m = tuMob t

-- | Towards the player, or some way along if it is far to walk, round
-- whatever is in the way. The route is looked up again every so often, as
-- everyone moves, and whenever it runs out. Creatures take turns at it, to
-- spread the work.
chase :: Turn -> Mob
chase t = case way of
  (x, z) : _ -> walk t (atan2 (x - mbX m) (z - mbZ m)) (min speed (distFrom (x, z) / dt)) m { mbPath = way }
  [] -> walk t (toPlayer t) speed m { mbPath = [] }
  where
    world = tuWorld t; dt = tuDt t; g = tuGame t; m = tuMob t; i = tuIndex t
    p = gPlayer g
    lv = level world (gArea g)
    speed = crSpeed (tuKind t)
    way | fracOf (mbAnim m / routeEvery + 0.38 * fromIntegral i) < dt / routeEvery || null left && not (null (mbPath m)) =
            if aim == playerAt p then route spotsAt (\q -> sightline world g (headAt q) (headAt (playerAt p))) (mobAt m) aim
              else case route spotsAt (const True) (mobAt m) aim of [] -> [(ax, az)]; ps -> ps
        | otherwise = left
    aim@(ax, _, az) | tuSees t && not (storeysApart (mbY m) (plY p)) = playerAt p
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

-- | How far a creature's body reaches from its middle, for walls and props.
mobRadius :: Float
mobRadius = 0.35

-- | Seconds between looks for a way round to the player.
routeEvery :: Float
routeEvery = 0.3
