-- | The fixed 256-colour palette: sixteen ramps of sixteen shades, plus the
-- lookup tables that light and fog palette indices without leaving the palette.
module Daggerhask.Palette
  ( Ramp (..), RGB
  , col, paletteRGB, nearest
  , lightTable, fogTable, tableLevels
  ) where

import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

type RGB = (Int, Int, Int)

data Ramp
  = Grey | Stone | Brown | Tan | Red | Fire | Gold | Leaf
  | Olive | Moss | Blue | Sky | Violet | Skin | Bone | Teal
  deriving (Eq, Show, Enum, Bounded)

-- | Palette index for a shade (0 dark .. 15 light) of a ramp. Index 0 is
-- reserved for "transparent", so the darkest grey is index 1.
col :: Ramp -> Float -> Word8
col r s = fromIntegral (max 1 (fromEnum r * 16 + max 0 (min 15 (round s))))

-- Dark, middle and light key colours of each ramp.
rampKeys :: Ramp -> (RGB, RGB, RGB)
rampKeys r = case r of
  Grey   -> ((0, 0, 0),    (112, 112, 116), (244, 244, 240))
  Stone  -> ((14, 12, 10), (104, 94, 80),   (190, 178, 156))
  Brown  -> ((16, 8, 4),   (98, 60, 30),    (184, 132, 80))
  Tan    -> ((30, 20, 10), (150, 118, 76),  (232, 208, 160))
  Red    -> ((22, 2, 2),   (142, 24, 18),   (236, 110, 88))
  Fire   -> ((60, 10, 0),  (226, 104, 12),  (255, 244, 170))
  Gold   -> ((34, 20, 2),  (172, 126, 28),  (252, 232, 124))
  Leaf   -> ((6, 14, 4),   (50, 88, 28),    (142, 176, 80))
  Olive  -> ((14, 14, 4),  (90, 88, 36),    (180, 174, 100))
  Moss   -> ((8, 12, 8),   (62, 76, 54),    (142, 154, 118))
  Blue   -> ((4, 4, 24),   (34, 50, 132),   (120, 150, 236))
  Sky    -> ((20, 30, 56), (92, 128, 172),  (206, 220, 230))
  Violet -> ((14, 4, 20),  (88, 42, 108),   (196, 142, 210))
  Skin   -> ((34, 14, 8),  (168, 108, 76),  (246, 206, 172))
  Bone   -> ((28, 22, 14), (156, 142, 108), (240, 232, 204))
  Teal   -> ((2, 18, 18),  (24, 100, 96),   (130, 214, 196))

paletteList :: [RGB]
paletteList =
  [ blend3 (rampKeys r) (fromIntegral s / 15) | r <- [minBound .. maxBound], s <- [0 .. 15 :: Int] ]
  where
    blend3 (a, b, c) t
      | t < 0.5   = mixRGB a b (t * 2)
      | otherwise = mixRGB b c (t * 2 - 1)

mixRGB :: RGB -> RGB -> Float -> RGB
mixRGB (a, b, c) (x, y, z) t = (f a x, f b y, f c z)
  where f p q = round (fromIntegral p + (fromIntegral q - fromIntegral p) * t)

paletteRGB :: U.Vector (Int, Int, Int)
paletteRGB = U.fromList paletteList

-- | Closest palette entry to a colour (never the transparent index).
nearest :: RGB -> Word8
nearest (r, g, b) = fromIntegral (1 + U.minIndex (U.map dist (U.tail paletteRGB)))
  where
    dist (x, y, z) =
      let dr = x - r; dg = y - g; db = z - b
      in 3 * dr * dr + 4 * dg * dg + 2 * db * db

tableLevels :: Int
tableLevels = 32

-- | @lightTable ! (level * 256 + index)@; level 0 is black, 31 is unchanged.
lightTable :: U.Vector Word8
lightTable = U.fromList
  [ if l == tableLevels - 1 then fromIntegral i
    else nearest (mixRGB (0, 0, 0) c (fromIntegral l / fromIntegral (tableLevels - 1)))
  | l <- [0 .. tableLevels - 1], (i, c) <- zip [0 :: Int ..] paletteList ]

-- | Same layout; level 0 is unchanged and 31 is entirely the haze colour.
fogTable :: RGB -> U.Vector Word8
fogTable haze = U.fromList
  [ if l == 0 then fromIntegral i
    else nearest (mixRGB c haze (fromIntegral l / fromIntegral (tableLevels - 1)))
  | l <- [0 .. tableLevels - 1], (i, c) <- zip [0 :: Int ..] paletteList ]
