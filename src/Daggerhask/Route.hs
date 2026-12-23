-- | Finding a way on foot past walls, props and other creatures: an A* search
-- over points half a metre apart, near whoever is walking.
module Daggerhask.Route (Spot (..), route) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import qualified Data.Vector as V

-- | Somewhere a body fits, as far as walls go.
data Spot = Spot
  { spFloor, spHighest :: !Float         -- ^ ground height in the middle, and the highest under the body
  , spRound :: [(Float, Float, Float)]   -- ^ round things within a metre or so: where, and how close the body's middle may come
  }

-- | The next few points to walk through to get within reach of a goal and in
-- sight of it. There are none if the straight way is clear, or if nowhere that
-- can be reached is any nearer than here. If the goal is out of reach, or too
-- far round, the way leads to the nearest place found.
route :: Float -> (Float -> Float -> Maybe Spot) -> ((Float, Float) -> Bool) -> Float -> (Float, Float) -> (Float, Float) -> [(Float, Float)]
route climb spotAt sees floor0 from@(x0, z0) goal@(gx, gz)
  | dist from goal <= reach || straight from short = []
  | otherwise = maybe [] (shorten . trace []) (search budget firsts (IM.fromList [ (i, (len, -1)) | (_, _, i, len) <- S.toList firsts ]) IS.empty Nothing)
  where
    short = let k = 1 - reach / dist from goal in (x0 + (gx - x0) * k, z0 + (gz - z0) * k)

    -- Points lie on multiples of the spacing, so that a crypt's corridors,
    -- five of them wide, have a row along each wall to pass someone by.
    west = round (x0 / spacing) - span' `div` 2; south = round (z0 / spacing) - span' `div` 2 :: Int
    place i = let (r, c) = i `divMod` span' in (fromIntegral (west + c) * spacing, fromIntegral (south + r) * spacing)
    spots = V.generate (span' * span') (uncurry spotAt . place)  -- lazy, so only those looked at are worked out

    -- Queued by estimated length, then nearness to the goal. The last part is
    -- the length so far.
    firsts = S.fromList
      [ (len + left i, left i, i, len) | i <- [0 .. span' * span' - 1], let q = place i, let len = dist from q, len < 2 * spacing, straight from q ]
    left = leftFrom . place
    leftFrom (x, z) = let dx = abs (gx - x); dz = abs (gz - z) in max 0 (max dx dz + (sqrt 2 - 1) * min dx dz - 1.09 * reach)

    -- 'came' has the shortest length yet to each point queued and the point
    -- before it, and 'best' is the nearest to the goal so far.
    search :: Int -> S.Set (Float, Float, Int, Float) -> IM.IntMap (Float, Int) -> IS.IntSet -> Maybe (Float, Int) -> Maybe (IM.IntMap (Float, Int), Int)
    search n open came done best = case S.minView open of
      Just ((_, h, i, len), rest)
        | IS.member i done -> search n rest came done best
        | dist (place i) goal <= reach && sees (place i) -> Just (came, i)
        | n > 0 ->
            let new = [ (len + d + left j, left j, j, len + d) | (j, d) <- nexts i, not (IS.member j done) ]
                (open', came') = foldl (offer i) (rest, came) new
            in search (n - 1) open' came' (IS.insert i done) (Just (maybe (h, i) (min (h, i)) best))
      _ -> case best of
        Just (h, i) | h < leftFrom from - spacing / 2 -> Just (came, i)
        _ -> Nothing
      where
        offer i (o, c) e@(_, _, j, len)
          | any ((<= len) . fst) (IM.lookup j c) = (o, c)
          | otherwise = (S.insert e o, IM.insert j (len, i) c)

    nexts i = case spots V.! i of
      Nothing -> []
      Just s ->
        [ (j, if dr /= 0 && dc /= 0 then spacing * sqrt 2 else spacing)
        | dr <- [-1, 0, 1], dc <- [-1, 0, 1], (dr, dc) /= (0, 0), Just j <- [at dr dc]
        , dr == 0 || dc == 0 || (fits =<< at dr 0) /= Nothing && (fits =<< at 0 dc) /= Nothing  -- no cutting corners
        , Just t <- [spots V.! j], passes (spFloor s) (place i) (place j) t ]
      where
        (r, c) = i `divMod` span'
        at dr dc | min (r + dr) (c + dc) < 0 || max (r + dr) (c + dc) >= span' = Nothing
                 | otherwise = Just ((r + dr) * span' + c + dc)
        fits j = () <$ spots V.! j

    -- One short step, given the ground height before it. Whoever is already
    -- too close to something may move off, but not closer.
    passes low a b t = spHighest t <= low + climb && and [ toSegment c a b >= min near (dist a c) | (x, z, near) <- spRound t, let c = (x, z) ]

    straight a@(ax, az) b@(bx, bz) = go (if a == from then floor0 else maybe floor0 spFloor (spotAt ax az)) a [1 .. n]
      where
        n = max 1 (ceiling (dist a b / 0.4)) :: Int
        go _ _ [] = True
        go low p (k : ks) =
          let t = fromIntegral k / fromIntegral n; q@(x, z) = (ax + (bx - ax) * t, az + (bz - az) * t)
          in case spotAt x z of
               Just s | passes low p q s -> go (spFloor s) q ks
               _ -> False

    trace ps (came, i) | i < 0 = ps
                       | otherwise = trace (place i : ps) (came, maybe (-1) snd (IM.lookup i came))
    -- Head for the furthest point that can be walked to directly.
    shorten ps = take 5 (maybe ps (`drop` ps) (listToMaybe [ k | (k, q) <- reverse (zip [0 ..] (take 12 ps)), straight from q ]))

-- | Metres between points; how close is close enough; how many points wide the
-- searched square is; and how many points to look at before giving up.
spacing, reach :: Float
spacing = 0.5
reach = 1.2

span', budget :: Int
span' = 65
budget = 1200

dist :: (Float, Float) -> (Float, Float) -> Float
dist (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

-- | How near a point comes to a straight line between two others.
toSegment :: (Float, Float) -> (Float, Float) -> (Float, Float) -> Float
toSegment c@(cx, cz) a@(ax, az) (bx, bz)
  | t <= 0 = dist a c
  | t >= 1 = dist (bx, bz) c
  | otherwise = dist (ax + dx * t, az + dz * t) c
  where
    dx = bx - ax; dz = bz - az
    t = ((cx - ax) * dx + (cz - az) * dz) / max 1e-9 (dx * dx + dz * dz)
