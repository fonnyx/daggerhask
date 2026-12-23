-- | A painted map of the whole province.
module Daggerhask.Atlas (atlasW, atlasH, atlas, onAtlas) where

import qualified Data.Map.Strict as M
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Palette
import Daggerhask.Province

-- | Size in pixels. It looks square, as pixels are taller than they are wide.
atlasW, atlasH :: Int
atlasW = 204
atlasH = 170

-- | Metres to a pixel, across and down.
scaleX, scaleZ :: Float
scaleX = 2 * provinceHalf / fromIntegral atlasW
scaleZ = 2 * provinceHalf / fromIntegral atlasH

-- | Where a place falls on the map, from its top left corner. North is up.
onAtlas :: Float -> Float -> (Int, Int)
onAtlas x z = (ffloor ((x - 256 + provinceHalf) / scaleX), atlasH - 1 - ffloor ((z - 256 + provinceHalf) / scaleZ))

-- | Palette indices by row: relief lit from the north-west, water and roads.
atlas :: U.Vector Word8
atlas = U.imap (\i c -> M.findWithDefault c i ink) ground
  where
    ground = U.generate (atlasW * atlasH) $ \i ->
      let (py, px) = i `quotRem` atlasW
          x = 256 - provinceHalf + (fromIntegral px + 0.5) * scaleX
          z = 256 + provinceHalf - (fromIntegral py + 0.5) * scaleZ
          e = elevation x z
          relief = max (-4) (min 4 ((e - elevation (x - 60) (z + 60)) * 0.35)) + 1.6 * (hash 801 px py - 0.5)
      in case landAt x z of
           _ | e < -13 -> col Blue (5 + relief * 0.4)
           Highland | e > 56 -> col Sky (12 + relief * 0.6)
                    | otherwise -> col Stone (8 + relief)
           Woods -> col Leaf (4.5 + relief)
           Heath -> col Violet (6 + relief * 0.7)
           Fen -> col Olive (5 + relief * 0.7)
           Vale -> col Leaf (8.5 + relief)
    ink = M.fromList [ (py * atlasW + px, col Tan 13) | r <- roads, ((a, b), (c, d)) <- zip (rdPath r) (drop 1 (rdPath r)), t <- [0, 0.25, 0.5, 0.75]
                     , let (px, py) = onAtlas (a + (c - a) * t) (b + (d - b) * t), px >= 0, py >= 0, px < atlasW, py < atlasH ]
