-- | Sines, cosines and angles that come out the same on every machine, which
-- those of the system's own library need not. Two copies of a game that are
-- linked each work everything out for themselves, so whatever the rules depend
-- on has to use these. Drawing and sound may use either.
--
-- There is only adding, multiplying and dividing in here, of which computers
-- all make the same. It is done in 'Double', so that hardly anything is lost by
-- the time it is rounded to a 'Float'.
module Daggerhask.Trig (sin, cos, atan2) where

import Prelude hiding (atan2, cos, sin)

sin, cos :: Float -> Float
sin x = narrow (quarter k r) where (k, r) = turned x
cos x = narrow (quarter (k + 1) r) where (k, r) = turned x
{-# NOINLINE sin #-}
{-# NOINLINE cos #-}

-- | How many quarter turns are nearest to an angle, and what is left over.
turned :: Float -> (Int, Double)
turned x
  | abs v < 1e9 = (k, v - fromIntegral k * halfPi)
  | otherwise = (0, 0)  -- nothing sensible is that large, nor is infinity
  where
    v = widen x
    k = let h = v / halfPi in truncate (if h < 0 then h - 0.5 else h + 0.5)

halfPi :: Double
halfPi = 1.5707963267948966

-- | The sine of so many quarter turns and a bit, by Taylor's series. The bit is
-- at most an eighth of a turn, where these are good to 13 digits.
quarter :: Int -> Double -> Double
quarter k r = case k `mod` 4 of
  0 -> s
  1 -> c
  2 -> -s
  _ -> -c
  where
    q = r * r
    s = r * (1 - q / 6 * (1 - q / 20 * (1 - q / 42 * (1 - q / 72 * (1 - q / 110 * (1 - q / 156))))))
    c = 1 - q / 2 * (1 - q / 12 * (1 - q / 30 * (1 - q / 56 * (1 - q / 90 * (1 - q / 132 * (1 - q / 182))))))

-- | The angle to a point, with its arguments in the usual order: up, and then
-- along.
atan2 :: Float -> Float -> Float
atan2 y x
  | y == 0 && not (x < 0 || isNegativeZero x) = y
  | y == 0 = if isNegativeZero y then narrow (-2 * halfPi) else narrow (2 * halfPi)
  | otherwise = narrow (if y < 0 then -a else a)
  where
    v = abs (widen y); u = abs (widen x)
    -- Within an eighth of a turn from one axis or the other.
    first = if v <= u then arc (v / u) else halfPi - arc (u / v)
    a = if x < 0 then 2 * halfPi - first else first
{-# NOINLINE atan2 #-}

-- | The angle whose tangent is this, between 0 and 1.
arc :: Double -> Double
arc t
  | t < 0.25 = small t
  | t < 0.7 = 0.4636476090008061 + small ((t - 0.5) / (1 + 0.5 * t))
  | otherwise = 0.5 * halfPi + small ((t - 1) / (1 + t))
  where
    small z = let q = z * z in z * (1 - q * (1 / 3 - q * (1 / 5 - q * (1 / 7 - q * (1 / 9 - q * (1 / 11 - q * (1 / 13 - q * (1 / 15 - q / 17))))))))

widen :: Float -> Double
widen = realToFrac
narrow :: Double -> Float
narrow = realToFrac
{-# INLINE widen #-}
{-# INLINE narrow #-}
