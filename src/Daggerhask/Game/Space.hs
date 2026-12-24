-- | What is in the way: walls, doors, water, steps and lines of sight.
module Daggerhask.Game.Space
  ( eyeHeight, doorOpenness, known, charted, blockedAt, barred, waterOver, wading, underBody, underfoot, slide
  , warily, freely, stopsBolt, sightline, footing, inDoorway
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Game.State
import Daggerhask.World

eyeHeight :: Float
eyeHeight = 1.65

doorOpenness :: Game -> Int -> Float
doorOpenness g i = case M.lookup i (gDoors g) of Just (DoorState o _) -> o; Nothing -> 0

-- | Does the player know of this door? A secret one has to have been opened, or
-- be seen with True Sight.
known :: Game -> Int -> Door -> Bool
known g i d = case dMake d of Secret _ _ -> M.member i (gDoors g) || plSight (gPlayer g); _ -> True

-- | Is this cell on the player's map? What lies behind a secret door stays off
-- it until the door is found.
charted :: Level -> Game -> (Int, Int, Int) -> Bool
charted lv g c = gArea g /= Crypt || S.member c (gSeen g) && maybe True (\i -> maybe True (known g i) (lvDoors lv V.!? i)) (lvHidden lv c)

-- | Is a point inside a wall, building or closed door?
blockedAt :: World -> Game -> Float -> Float -> Float -> Bool
blockedAt = blockedBy (const True)

-- | The same for sight and bolts, which go through bars and over water.
opaqueAt :: World -> Game -> Float -> Float -> Float -> Bool
opaqueAt = blockedBy (not . barred)

-- | Is this something that only a lever opens?
barred :: Door -> Bool
barred d = case dMake d of Portcullis -> True; Flood _ -> True; _ -> False

-- | How deep the water is over the ground at a place in a crypt.
waterOver :: World -> Game -> Place -> Float
waterOver world g q@(x, y, z) = case if gArea g == Crypt then lvWater lv q else Nothing of
  Just (top, drain) -> max 0 (top - maybe 0 ((* floodDepth) . doorOpenness g) drain - lvFloor lv x y z)
  Nothing -> 0
  where lv = wCrypt world

-- | What is left of someone's speed at a place, if their feet are in water.
wading :: World -> Game -> Place -> Float
wading world g q@(x, y, z)
  | depth <= 0 || y - lvFloor (wCrypt world) x y z > depth = 1
  | otherwise = 1 - 0.45 * min 1 (depth / 0.4)
  where depth = waterOver world g q

blockedBy :: (Door -> Bool) -> World -> Game -> Float -> Float -> Float -> Bool
blockedBy counts world g x y z = lvSolid lv x y z || (gArea g == Crypt && V.any id (V.imap shut (lvDoors lv)))
  where
    lv = level world (gArea g)
    -- Someone about to step up into a doorway is still a little below it.
    shut i d = y >= dY d - climb && y <= dY d + dHeight d && abs (across d) < thick d && abs (along d) <= dHalf d && doorOpenness g i < 0.6 && counts d
    thick d = case dMake d of Flood _ -> dHalf d; _ -> 0.2
    across d = if dSpansX d then z - dZ d else x - dX d
    along d = if dSpansX d then x - dX d else z - dZ d

-- | Points all over the square that a body of some radius takes up.
underBody :: Float -> Float -> Float -> [(Float, Float)]
underBody r x z = [ (x + i, z + j) | i <- [-r, 0, r], j <- [-r, 0, r] ]

-- | The ground under a body of some radius that comes to a place, if it fits
-- there: how low it is, where the body would stand and how high it is. There
-- must be nothing solid in the way, no step higher than 'climb', and no drop
-- deeper than some limit, on the way or once there. Nothing may hang too low
-- over any part of the body for the height that it ends up at, or it would be
-- held fast there.
underfoot :: World -> Game -> Float -> Float -> Place -> Maybe (Float, Float, Float)
underfoot world g r deepest (x, y, z) = case mapM under (underBody r x z) of
  Just spots | least >= stand - deepest, all (>= max stand y + headroom) roofs -> Just (least, stand, most)
    where (fs, roofs) = unzip spots
          least = minimum fs; most = maximum fs
          stand = if gArea g == Wilds then lvFloor lv x y z else most  -- see 'footing'
  _ -> Nothing
  where
    lv = level world (gArea g)
    under (a, b)
      | f > y + climb || f < y - deepest || blockedAt world g a h b = Nothing
      | otherwise = Just (f, lvCeil lv a h b)
      where f = lvFloor lv a y b; h = max f y

-- | Slide a body of some radius along walls and around obstacles. It may climb
-- at most 'climb', and go over ledges no deeper than some limit.
slide :: World -> Game -> Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> (Float, Float)
slide world g r deepest y (x, z) (dx, dz)
  | not (touching (x', z')) = (x', z')
  | free px pz && not (touching (px, pz)) = (px, pz)
  | touching (x, z) = (x', z')  -- already inside one, so let it walk out
  | otherwise = (x, z)
  where
    lv = level world (gArea g)
    x' = if free (x + dx) z then x + dx else x
    z' = if free x' (z + dz) then z + dz else z
    free a b = underfoot world g r deepest (a, y, b) /= Nothing && (lvDeep lv x z || not (or [ lvDeep lv p q | (p, q) <- underBody r a b ]))
    touching (a, b) = or [ apart o a b < obRadius o + r - 0.001 | o <- lvObstacles lv a b ]
    apart o a b = sqrt ((a - obX o) ^ (2 :: Int) + (b - obZ o) ^ (2 :: Int))
    -- Pushing straight out of a round obstacle carries the body around it.
    (px, pz) = foldl push (x', z') (lvObstacles lv x' z')
    push (a, b) o
      | d >= reach = (a, b)
      | d < 0.001 = (obX o + reach, b)
      | otherwise = (obX o + (a - obX o) * reach / d, obZ o + (b - obZ o) * reach / d)
      where d = apart o a b; reach = obRadius o + r

-- | As far as a body may fall off a ledge: creatures go only where they could
-- climb back, but the player anywhere.
warily, freely :: Float
warily = climb
freely = 1 / 0

-- | Would a bolt stop at this point, leaving creatures aside?
stopsBolt :: World -> Game -> Float -> Float -> Float -> Bool
stopsBolt world g x y z = opaqueAt world g x y z || y < lvFloor lv x (y - climb) z || y > lvCeil lv x (y - climb) z || or
  [ y < obTop o && (x - obX o) ^ (2 :: Int) + (z - obZ o) ^ (2 :: Int) < obRadius o * obRadius o | o <- lvObstacles lv x z ]
  where lv = level world (gArea g)

-- | Is there nothing solid between two points? Whether people can see each
-- other goes by their heads; see 'headAt'.
sightline :: World -> Game -> Place -> Place -> Bool
sightline world g (x0, y0, z0) (x1, y1, z1) = not (any blocked [1 .. n - 1])
  where
    n = max 1 (ceiling (sqrt ((x1 - x0) ^ (2 :: Int) + (y1 - y0) ^ (2 :: Int) + (z1 - z0) ^ (2 :: Int)) / 0.3)) :: Int
    blocked i = let t = fromIntegral i / fromIntegral n in opaqueAt world g (x0 + (x1 - x0) * t) (y0 + (y1 - y0) * t) (z0 + (z1 - z0) * t)

-- | The height anyone would stand at, coming to a point at some height.
-- Furniture and ledges bear anyone with so much as a foot on them. They would
-- sink in beside them otherwise, and be held fast.
footing :: World -> Game -> Float -> Float -> Float -> Float
footing world g y x z
  | gArea g /= Wilds = maximum (lvFloor lv x y z : [ h | (a, b) <- underBody 0.35 x z, not (lvSolid lv a (y + 1) b), let h = lvFloor lv a y b, h <= y + climb ])
  | otherwise = lvFloor lv x y z
  where lv = level world (gArea g)

-- | Is someone standing in a doorway?
inDoorway :: Door -> Place -> Bool
inDoorway d (x, y, z) = abs (x - dX d) < 0.9 && abs (z - dZ d) < 0.9 && not (storeysApart y (dY d))
