-- | Finding a way on foot past walls, props and other creatures: an A* search
-- over points half a metre apart, near whoever is walking, on every storey.
module Daggerhask.Route (Spot (..), route) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.World (Place, climb, storeysApart)

-- | Somewhere a body fits, as far as walls go.
data Spot = Spot
  { spFloor, spLowest, spHighest :: !Float   -- ^ the height a body stands at, and the lowest and highest ground under it
  , spRound :: [(Float, Float, Float)]   -- ^ round things within a metre or so: where, and how close the body's middle may come
  }

-- | The next few points to walk through to get within reach of a goal and in
-- sight of it. There are none if the straight way is clear, or if nowhere that
-- can be reached is any nearer than here. If the goal is out of reach, or too
-- far round, the way leads to the nearest place found. It is told the spots on
-- each storey at a point, and which places the goal can be seen from.
route :: (Float -> Float -> [Spot]) -> (Place -> Bool) -> Place -> Place -> [(Float, Float)]
route spotsAt sees (x0, floor0, z0) (gx, goalFloor, gz)
  | (if dist from goal <= reach then Just floor0 else walk short) `arrives` goalFloor = []
  | otherwise = maybe [] (map point . shorten . trace []) (search (if storeysApart floor0 goalFloor then 2 * budget else budget) firsts (IM.fromList [ (n, (len, -1)) | (_, _, n, len) <- S.toList firsts ]) IS.empty Nothing)
  where
    from = (x0, z0); goal = (gx, gz)
    short = let k = 1 - reach / dist from goal in (x0 + (gx - x0) * k, z0 + (gz - z0) * k)
    arrives f y = maybe False (not . storeysApart y) f

    -- Points lie on multiples of the spacing, so that a crypt's corridors,
    -- five of them wide, have a row along each wall to pass someone by. A spot
    -- is numbered by its point and then its storey.
    west = round (x0 / spacing) - span' `div` 2; south = round (z0 / spacing) - span' `div` 2 :: Int
    place i = let (r, c) = i `divMod` span' in (fromIntegral (west + c) * spacing, fromIntegral (south + r) * spacing)
    spots = V.generate (span' * span') (zip [0 ..] . take storeys . uncurry spotsAt . place)  -- lazy, so only those looked at are worked out
    point n = place (n `div` storeys)
    spot n = snd ((spots V.! (n `div` storeys)) !! (n `mod` storeys))

    -- Queued by estimated length, then nearness to the goal. The last part is
    -- the length so far.
    firsts = S.fromList
      [ (len + left n, left n, n, len) | i <- [0 .. span' * span' - 1], let q = place i, let len = dist from q, len < 2 * spacing
      , Just f <- [walk q], (k, s) <- spots V.! i, spFloor s == f, let n = i * storeys + k ]
    left n = leftFrom (point n) (spFloor (spot n))
    -- The way to another storey is at least as long as its stairs.
    leftFrom (x, z) y =
      let dx = abs (gx - x); dz = abs (gz - z)
      in max (if storeysApart y goalFloor then abs (goalFloor - y) / steepest else 0) (max 0 (max dx dz + (sqrt 2 - 1) * min dx dz - 1.09 * reach))

    -- 'came' has the shortest length yet to each spot queued and the spot
    -- before it, and 'best' is the nearest to the goal so far.
    search :: Int -> S.Set (Float, Float, Int, Float) -> IM.IntMap (Float, Int) -> IS.IntSet -> Maybe (Float, Int) -> Maybe (IM.IntMap (Float, Int), Int)
    search tries open came done best = case S.minView open of
      Just ((_, h, n, len), rest)
        | IS.member n done -> search tries rest came done best
        | (x, z) <- point n, y <- spFloor (spot n), dist (x, z) goal <= reach, not (storeysApart y goalFloor), sees (x, y, z) -> Just (came, n)
        | tries > 0 ->
            let new = [ (len + d + left n', left n', n', len + d) | (n', d) <- nexts n, not (IS.member n' done) ]
                (open', came') = foldl (offer n) (rest, came) new
            in search (tries - 1) open' came' (IS.insert n done) (Just (maybe (h, n) (min (h, n)) best))
      _ -> case best of
        Just (h, n) | h < leftFrom from floor0 - spacing / 2 -> Just (came, n)
        _ -> Nothing
      where
        offer n (o, c) e@(_, _, n', len)
          | any ((<= len) . fst) (IM.lookup n' c) = (o, c)
          | otherwise = (S.insert e o, IM.insert n' (len, n) c)

    nexts n =
        [ (j * storeys + k, if dr /= 0 && dc /= 0 then spacing * sqrt 2 else spacing)
        | dr <- [-1, 0, 1], dc <- [-1, 0, 1], (dr, dc) /= (0, 0), Just j <- [at dr dc]
        , dr == 0 || dc == 0 || fits (at dr 0) && fits (at 0 dc)  -- no cutting corners
        , (k, t) <- spots V.! j, passes low (place i) (place j) t ]
      where
        i = n `div` storeys
        low = spFloor (spot n)
        (r, c) = i `divMod` span'
        at dr dc | min (r + dr) (c + dc) < 0 || max (r + dr) (c + dc) >= span' = Nothing
                 | otherwise = Just ((r + dr) * span' + c + dc)
        fits = maybe False (any (steps low . snd) . (spots V.!))

    -- Can a spot be stepped to from ground of some height, and back?
    steps low t = spHighest t <= low + climb && spLowest t >= low - climb
    -- One short step. Whoever is already too close to something may move off,
    -- but not closer.
    passes low a b t = steps low t && and [ toSegment c a b >= min near (dist a c) | (x, z, near) <- spRound t, let c = (x, z) ]

    -- Go straight to a point, if that can be done, and find the ground there.
    walk (bx, bz) = go floor0 from [1 .. n]
      where
        n = max 1 (ceiling (dist from (bx, bz) / 0.4)) :: Int
        go low _ [] = Just low
        go low p (k : ks) =
          let t = fromIntegral k / fromIntegral n; q@(x, z) = (x0 + (bx - x0) * t, z0 + (bz - z0) * t)
          in case filter (passes low p q) (spotsAt x z) of
               [] -> Nothing
               ss -> go (spFloor (last ss)) q ks

    trace ns (came, n) | n < 0 = ns
                       | otherwise = trace (n : ns) (came, maybe (-1) snd (IM.lookup n came))
    -- Head for the furthest spot that can be walked to directly.
    shorten ns = take 5 (maybe ns (`drop` ns) (listToMaybe [ k | (k, n) <- reverse (zip [0 ..] (take 12 ns)), walk (point n) == Just (spFloor (spot n)) ]))

-- | Metres between points; how close is close enough; how many points wide the
-- searched square is; and how many spots to look at before giving
-- up, twice as many if the goal is on another storey.
spacing, reach :: Float
spacing = 0.5
reach = 1.2

span', budget :: Int
span' = 65
budget = 1200

-- | The most storeys looked at, and the steepest that stairs rise.
storeys :: Int
storeys = 4

steepest :: Float
steepest = 0.6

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
