-- | Procedural 64x64 wall, floor and terrain textures, and the sky panoramas.
module Daggerhask.Texture
  ( Texture (..), mkTexture, ripAt, Tex (..), textures, SkyKind (..), skyTexture, skyWidth, skyHorizon, hazeOf
  ) where

import Data.Bits (shiftR)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

import Daggerhask.Noise
import Daggerhask.Palette

-- | Paletted image. World textures must have power-of-two sides (they wrap).
data Texture = Texture
  { tW :: !Int, tH :: !Int, tPix :: !(U.Vector Word8)
  , tRip :: U.Vector Word8  -- ^ Shrunken copies for drawing far away, or empty; see 'withRip'.
  }

mkTexture :: Int -> Int -> (Int -> Int -> Word8) -> Texture
mkTexture w h f = Texture w h (U.generate (w * h) (\i -> let (y, x) = i `quotRem` w in f x y)) U.empty

-- | Add copies of a 64x64 texture shrunk separately across and down by every
-- power of two, so that a roof seen at a slant blurs only the way it is
-- squashed. They share one 128x128 image, laid out by 'ripAt'.
withRip :: Texture -> Texture
withRip t = t { tRip = U.generate (128 * 128) texel }
  where
    texel o = let (y, x) = o `quotRem` 128; (i, u) = place 0 x; (j, v) = place 0 y
              in if i + j == 0 then tPix t U.! (v * 64 + u) else average (u * 2 ^ i) (v * 2 ^ j) (2 ^ i) (2 ^ j)
    -- Undoes 'ripAt': which copy a row or column belongs to, and where in it.
    place :: Int -> Int -> (Int, Int)
    place l a | l == 6 = (6, 0)
              | a < ripAt (l + 1) 0 = (l, a - ripAt l 0)
              | otherwise = place (l + 1) a
    -- Light adds up in linear terms, not in the palette's gamma-coded ones.
    average :: Int -> Int -> Int -> Int -> Word8
    average u v w h = nearest (back rs, back gs, back bs)
      where
        (rs, gs, bs) = foldl' add (0, 0, 0) [ linear U.! fromIntegral (tPix t U.! (y * 64 + x)) | y <- [v .. v + h - 1], x <- [u .. u + w - 1] ]
        add (!r, !g, !b) (r', g', b') = (r + r', g + g', b + b')
        back c = round (255 * (c / fromIntegral (w * h)) ** (1 / 2.2))

-- | Where a texel coordinate falls, along either side of 'tRip', in the copy
-- shrunk by 2^l (0 to 6).
ripAt :: Int -> Int -> Int
ripAt l a = 128 - 128 `shiftR` l + a `shiftR` l
{-# INLINE ripAt #-}

-- | The palette in linear light.
linear :: U.Vector (Float, Float, Float)
linear = U.map (\(r, g, b) -> (f r, f g, f b)) paletteRGB
  where f c = (fromIntegral c / 255) ** 2.2

data Tex
  = TBrick | TBrickMoss | TFlagstone | TVault
  | TGrass | TMeadow | TDirt | TCobble | TRock
  | TTimber | TTimberWindow | TTimberDoor
  | TAshlar | TAshlarWindow | TAshlarDoor
  | TShingle | TSlate | TDoor | TPortal
  | THeath | TMarsh | TSnow | TWater | TThatch
  deriving (Eq, Show, Enum, Bounded)

textures :: V.Vector Texture
textures = V.fromList [ withRip (mkTexture 64 64 (paint t)) | t <- [minBound .. maxBound] ]

grain :: Int -> Int -> Int -> Float
grain s x y = hash s x y - 0.5

-- | Tileable noise over a 64-texel tile, with @p@ features per side.
tile :: Int -> Int -> Int -> Int -> Float
tile s p x y = fbm 3 s p (fromIntegral (x * p) / 64) (fromIntegral (y * p) / 64)

paint :: Tex -> Int -> Int -> Word8
paint t x y = case t of
  TBrick        -> blocks Stone 11 32 16 6.6 x y
  TBrickMoss
    | tile 40 4 x y + fromIntegral y / 260 > 0.62 -> col Moss (3 + 8 * tile 41 16 x y + 2 * grain 2 x y)
    | otherwise -> blocks Stone 11 32 16 6.2 x y
  TFlagstone    -> blocks Stone 23 32 32 5.4 x y
  TVault        -> col Stone (1.5 + 6 * tile 31 8 x y + 1.5 * grain 3 x y)
  TGrass        -> col Leaf (3.4 + 6 * tile 51 8 x y + 3.4 * grain 4 x y)
  TMeadow
    | hash 77 x y > 0.985 -> col Gold 12
    | tile 53 4 x y > 0.56 -> col Olive (4 + 6 * tile 52 8 x y + 3 * grain 5 x y)
    | otherwise -> col Leaf (4 + 6 * tile 51 8 x y + 3.2 * grain 4 x y)
  TDirt
    | hash 78 x y > 0.97 -> col Stone 9
    | otherwise -> col Brown (4.5 + 6 * tile 54 8 x y + 2 * grain 6 x y)
  TCobble       -> cobble x y
  TRock         -> col Stone (2 + 10 * tile 55 4 x y + 2 * grain 7 x y)
  TTimber       -> timber True x y
  TTimberWindow -> window (timber True x y) x y
  TTimberDoor   -> doorway (timber False x y) x y
  TAshlar       -> ashlar x y
  TAshlarWindow -> window (ashlar x y) x y
  TAshlarDoor   -> doorway (ashlar x y) x y
  TShingle      -> shingle Red 4.6 x y
  TSlate        -> shingle Sky 3.6 x y
  TDoor         -> planks x y
  TPortal       -> portal x y
  THeath
    | tile 57 8 x y > 0.53 -> col Violet (3.4 + 6 * tile 58 16 x y + 2.4 * grain 17 x y)
    | otherwise -> col Olive (3 + 6 * tile 52 8 x y + 3 * grain 5 x y)
  TMarsh
    | tile 59 4 x y > 0.6 -> col Moss (2 + 3 * tile 41 8 x y)
    | otherwise -> col Olive (2 + 7 * tile 52 8 x y + 2.6 * grain 18 x y)
  TSnow
    | tile 55 4 x y < 0.36 -> col Stone (5 + 6 * tile 55 8 x y + 2 * grain 7 x y)
    | otherwise -> col Sky (11 + 4 * tile 56 4 x y + 1.2 * grain 19 x y)
  TWater        -> let ripple = tile 60 4 x ((y * 3) `mod` 64) in col Blue (3.6 + 4 * ripple + (if ripple > 0.66 then 3 else 0) + 0.8 * grain 20 x y)
  TThatch
    | y `mod` 16 == 15 -> col Brown (2 + 2 * hash 82 x y)
    | otherwise -> col Tan (4 + fromIntegral (y `mod` 16) * 0.12 + 4 * noise 83 64 (fromIntegral x) (fromIntegral y / 8) + 1.6 * grain 21 x y)

ashlar :: Int -> Int -> Word8
ashlar = blocks Tan 61 16 16 6.8

-- | Staggered masonry with bevelled edges and a tone per block.
blocks :: Ramp -> Int -> Int -> Int -> Float -> Int -> Int -> Word8
blocks ramp s bw bh base x y
  | lx == 0 || ly == 0 = col ramp (1.2 + grain s x y)
  | otherwise = col ramp (base + tone + bevel + 4.5 * (tile (s + 3) 8 x y - 0.5) + 1.6 * grain s x y)
  where
    row = y `div` bh
    sx = (x + if odd row then bw `div` 2 else 0) `mod` 64
    lx = sx `mod` bw; ly = y `mod` bh
    tone = 2.6 * (hash (s + 1) (sx `div` bw) row - 0.5)
    bevel | ly == 1 || lx == 1 = 1.8
          | ly == bh - 1 || lx == bw - 1 = -1.8
          | otherwise = 0

cobble :: Int -> Int -> Word8
cobble x y = if edge < 1.4 then col Stone (2 + grain 9 x y)
             else col Grey (4.6 + 3.4 * hash 63 (cx `mod` 8) (cy `mod` 8) + min 2 (edge * 0.5) + 1.6 * grain 8 x y)
  where
    gx = x `div` 8; gy = y `div` 8
    centres = [ (d (px i j) (py i j), i, j) | i <- [gx - 1 .. gx + 1], j <- [gy - 1 .. gy + 1] ]
    px i j = fromIntegral (i * 8) + 1 + 6 * hash 61 (i `mod` 8) (j `mod` 8)
    py i j = fromIntegral (j * 8) + 1 + 6 * hash 62 (i `mod` 8) (j `mod` 8)
    d a b = sqrt ((a - fromIntegral x) ^ (2 :: Int) + (b - fromIntegral y) ^ (2 :: Int)) :: Float
    (d1, cx, cy) = minimum centres
    d2 = minimum [ q | (q, i, j) <- centres, (i, j) /= (cx, cy) ]
    edge = d2 - d1

wood :: Ramp -> Float -> Int -> Int -> Word8
wood ramp base x y = col ramp (base + 4 * (noise 71 32 (fromIntegral x / 2) (fromIntegral y / 12) - 0.5) + 1.5 * grain 10 x y)

-- | Plaster in an oak frame. Each side carries half a post, so neighbouring
-- bays share a whole one and the corners of a building are never left bare.
-- Braces run from the posts down to the bottom rail, clear of any window.
timber :: Bool -> Int -> Int -> Word8
timber braced x y
  | side < 3 = if x == 2 then edge else wood Brown 4.4 x y
  | y < 5 || y > 58 = if y == 4 || y == 63 then edge else wood Brown 4.4 y x
  | braced && abs slant < 3 = if slant == -2 then edge else wood Brown 4.8 (slant + 8) y
  | otherwise = col Bone (9.6 + 3 * (tile 72 8 x y - 0.5) + 1.2 * grain 11 x y - shade)
  where
    side = min x (63 - x)
    slant = side - (y - 36)
    edge = col Brown 1.5
    -- Shadow cast on the plaster by the timber above or to the left of it.
    shade = if y == 5 || x == 3 || (braced && slant == -3) then 2 else 0

window :: Word8 -> Int -> Int -> Word8
window wall x y
  | x < 19 || x > 44 || y < 16 || y > 44 = wall
  | x < 22 || x > 41 || y < 19 || y > 41 = wood Brown (if y < 19 then 7 else 5) x y
  | (x - 22) `mod` 7 == 0 || (y - 19) `mod` 8 == 0 = col Grey 3
  | otherwise = col Sky (3 + fromIntegral (64 - x - y `div` 2) * 0.14 + 2 * hash 73 (x `div` 7) (y `div` 8))

doorway :: Word8 -> Int -> Int -> Word8
doorway wall x y
  | x < 17 || x > 46 || y < 12 = wall
  | x < 20 || x > 43 || y < 15 = col Stone (7 + 2 * grain 12 x y + if x == 17 || y == 12 then 2 else 0)
  | otherwise = planks ((x - 20) * 64 `div` 24) ((y - 15) * 64 `div` 49)

planks :: Int -> Int -> Word8
planks x y
  | (x - 50) ^ (2 :: Int) + (y - 34) ^ (2 :: Int) < 9 = col Gold (10 - fromIntegral (y - 34) * 1.4)
  | (y > 8 && y < 14) || (y > 48 && y < 54) =
      if x `mod` 10 == 5 && y `mod` 40 == 11 then col Grey 11 else col Grey (4 + 1.4 * grain 13 x y - (if y == 13 || y == 53 then 2 else 0))
  | x `mod` 11 == 0 = col Brown 1
  | otherwise = wood Brown (5.6 + 1.6 * hash 74 (x `div` 11) 0) x y

-- | The crypt gate: iron-bound doors in a dark arch.
portal :: Int -> Int -> Word8
portal x y
  | r > 30 && y < 32 || x < 2 || x > 61 = blocks Stone 11 16 16 7 x y
  | r > 25 && y < 32 || x < 7 || x > 56 = col Stone (9 + 2 * grain 14 x y - fromIntegral (abs (x - 32)) * 0.06)
  | x == 31 || x == 32 = col Grey 1
  | (x `elem` [28, 35]) && y > 34 && y < 42 = col Gold 11
  | y `mod` 18 < 3 = col Grey (5 + grain 15 x y)
  | otherwise = wood Brown 3.6 x y
  where r = sqrt (fromIntegral ((x - 32) * (x - 32) + (y - 32) * (y - 32))) :: Float

shingle :: Ramp -> Float -> Int -> Int -> Word8
shingle ramp base x y
  | ly == 7 = col ramp 1
  | lx == 0 = col ramp (base - 3)
  | otherwise = col ramp (base + 2.6 * hash 81 (sx `div` 8) row + fromIntegral ly * 0.35 + 1.8 * grain 16 x y)
  where
    row = y `div` 8; ly = y `mod` 8
    sx = (x + (row `mod` 2) * 4) `mod` 64
    lx = sx `mod` 8

data SkyKind = SkyDay | SkyDusk | SkyNight deriving (Eq, Show, Enum, Bounded)

-- | Colour distant terrain fades to; matches the sky at the horizon.
hazeOf :: SkyKind -> RGB
hazeOf SkyDay = (170, 188, 202)
hazeOf SkyDusk = (176, 116, 82)
hazeOf SkyNight = (12, 14, 30)

-- | Panorama of the whole dome: columns are compass directions and rows run
-- evenly from straight up (0) down to the horizon ('skyHorizon').
skyWidth, skyHeight, skyHorizon :: Int
skyWidth = 2048
skyHeight = 512
skyHorizon = 505

skyTexture :: SkyKind -> Texture
skyTexture kind = mkTexture skyWidth skyHeight pixel
  where
    (hr, hg, hb) = let (r, g, b) = hazeOf kind in (fromIntegral r, fromIntegral g, fromIntegral b) :: (Float, Float, Float)
    (zr, zg, zb) = case kind of
      SkyDay -> (52, 92, 160); SkyDusk -> (48, 40, 92); SkyNight -> (4, 4, 14)
    (cr, cg, cb) = case kind of
      SkyDay -> (236, 238, 236); SkyDusk -> (232, 142, 92); SkyNight -> (28, 30, 48)
    (mr, mg, mb) = case kind of
      SkyDay -> (110, 130, 158); SkyDusk -> (96, 60, 72); SkyNight -> (6, 7, 18)
    -- Quantising through a small cube keeps nearest-colour searches cheap.
    cube = U.generate 32768 (\i -> nearest ((i `quot` 1024) * 8 + 4, (i `quot` 32 `rem` 32) * 8 + 4, (i `rem` 32) * 8 + 4))
    haze = nearest (hazeOf kind)
    look :: Float -> Float -> Float -> Word8
    look r g b = cube U.! ((q r * 32 + q g) * 32 + q b)
      where q v = max 0 (min 31 (truncate v `quot` 8)) :: Int
    ridge = U.generate 2048 (\x ->
      let a = fromIntegral x / 2048 in 208 + 44 * (1 - fbm 5 91 6 (a * 6) 0.5) - 14 :: Float)
    around = U.generate skyWidth (\x -> let a = 2 * pi * fromIntegral x / fromIntegral skyWidth in (sin a, cos a) :: (Float, Float))
    elevation y = max 0 (fromIntegral (skyHorizon - y)) * pi / 2 / fromIntegral skyHorizon :: Float
    -- Per row: sine and cosine of the elevation, and height on the flat
    -- backdrop (255 horizon, 0 high) that the gradient and hills are drawn on.
    rowInfo = U.generate skyHeight (\y -> let e = elevation y in (sin e, cos e, max 0 (249 - 215 * tan (min 1.5 e)) + max 0 (fromIntegral (y - skyHorizon))))
    sunUp = if kind == SkyDusk then 0.24 else 0.69 :: Float
    sunAround = 2 * pi * 1420 / 2048 :: Float
    pixel x y
      | fy > ridge U.! x = if fy > 250 then haze
          else let k = 0.35 + 0.65 * max 0 ((fy - 214) / 40) in look (lerp mr hr k) (lerp mg hg k) (lerp mb hb k)
      | disc < 1 = case kind of
          SkyNight -> col Bone (13 - 3 * noise 97 64 (fromIntegral x / 5) (fromIntegral y / 5))
          _ -> col Fire (15 - disc * 1.5)
      | kind == SkyNight && cloud < 0.25 && hash 95 gx gy > 0.9965 = col Grey (7 + 8 * hash 96 gx gy)
      | otherwise = look (mixc zr hr cr) (mixc zg hg cg) (mixc zb hb cb)
      where
        (sa, ca) = around U.! x
        (se, ce, fy) = rowInfo U.! y
        t = (fy / 255) ** 1.6
        -- Clouds lie on a flat layer overhead, so they do not converge.
        layer = 2.6 * ce / (se + 0.35)
        n = fbm 5 93 64 (layer * sa + 20) (layer * ca + 20)
        cloud = max 0 (min 1 ((n - 0.5) * 4.5)) * 0.9
        -- Grain and stars sit on an equal-area grid, even right overhead.
        spread = 460 * sqrt (max 0 (1 - se))
        gx = ffloor (spread * sa); gy = ffloor (spread * ca)
        dither = (hash 94 gx gy - 0.5) * 9
        glow = max 0 (1 - disc / 9) * (if kind == SkyNight then 14 else 50)
        mixc z h c = lerp (lerp z h t) c (cloud * 0.8) + dither + glow
        disc = acos (max (-1) (min 1 (se * sin sunUp + ce * cos sunUp * (sa * sin sunAround + ca * cos sunAround)))) / 0.042
    lerp a b k = a + (b - a) * k
