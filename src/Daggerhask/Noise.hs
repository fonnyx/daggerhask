-- | Deterministic hashing and tileable value noise.
module Daggerhask.Noise (hash, hashI, noise, fbm, smooth, ffloor) where

import Data.Bits (shiftR, xor)
import Data.Word (Word32)

-- | Pseudo-random value in [0,1) from a seed and two coordinates.
hash :: Int -> Int -> Int -> Float
hash s x y = fromIntegral (mix s x y `shiftR` 8) / 16777216

-- | Pseudo-random integer in [0,n).
hashI :: Int -> Int -> Int -> Int -> Int
hashI n s x y = min (n - 1) (floor (hash s x y * fromIntegral n))

mix :: Int -> Int -> Int -> Word32
mix s x y = fin (fin (fin (fromIntegral s * 0x9E3779B1 + 0x7F4A7C15) `xor` (fromIntegral x * 0x85EBCA6B)) `xor` (fromIntegral y * 0xC2B2AE35))
  where
    fin a0 =
      let a1 = (a0 `xor` (a0 `shiftR` 16)) * 0x7FEB352D
          a2 = (a1 `xor` (a1 `shiftR` 15)) * 0x846CA68B
      in a2 `xor` (a2 `shiftR` 16)

smooth :: Float -> Float
smooth t = t * t * (3 - 2 * t)

ffloor :: Float -> Int
ffloor x = let t = truncate x in if fromIntegral t > x then t - 1 else t
{-# INLINE ffloor #-}

-- | Value noise in [0,1) that repeats every @period@ lattice cells.
noise :: Int -> Int -> Float -> Float -> Float
noise s period x y = lerp (lerp a b u) (lerp c d u) v
  where
    ix = ffloor x; iy = ffloor y
    u = smooth (x - fromIntegral ix); v = smooth (y - fromIntegral iy)
    at i j = hash s (i `mod` period) (j `mod` period)
    a = at ix iy; b = at (ix + 1) iy; c = at ix (iy + 1); d = at (ix + 1) (iy + 1)
    lerp p q t = p + (q - p) * t

-- | Fractal noise in [0,1), tileable with the given base period.
fbm :: Int -> Int -> Int -> Float -> Float -> Float
fbm octaves s period x0 y0 = go octaves s period x0 y0 0.5 0 0
  where
    go 0 _ _ _ _ _ total acc = acc / max 1e-6 total
    go n s' p x y amp total acc =
      go (n - 1 :: Int) (s' + 1) (p * 2) (x * 2) (y * 2) (amp / 2) (total + amp) (acc + amp * noise s' p x y)
