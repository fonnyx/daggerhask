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
  | TBoards | TCarpet | TLinen | TGoods | TBottles | TRack | TGlass  -- ^ indoors
  | TPlate | TSpikePlate  -- ^ floors that set off traps
  | TMurk  -- ^ water underground
  | TBars | TSpikes  -- ^ with holes in them
  deriving (Eq, Show, Enum, Bounded)

textures :: V.Vector Texture
textures = V.fromList [ (if t `elem` [TBars, TSpikes] then id else withRip) (mkTexture 64 64 (paint t)) | t <- [minBound .. maxBound] ]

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
  TBars         -> bars x y
  TMurk         -> let ripple = tile 62 5 x ((y * 2) `mod` 64) in col Teal (1.6 + 4.6 * ripple + (if ripple > 0.64 then 2.4 else 0) + 0.8 * grain 88 x y)
  TPlate
    | out > 17 -> paint TFlagstone x y
    | out > 16 -> col Stone 1
    | out > 14 -> col Stone (if x + y < 64 then 9 else 4)
    | abs (r - 8) < 1.2 || r < 2 -> col Stone 2
    | otherwise -> col Stone (6.4 + 1.6 * grain 85 x y)
  TSpikePlate
    | out > 17 -> paint TFlagstone x y
    | out > 16 -> col Stone 1
    | hx < 3 && hy < 3 -> col Grey (if hx == 0 || hy == 0 then 2 else 0.6)
    | hx == 3 && hy < 4 || hy == 3 && hx < 4 -> col Stone 9
    | otherwise -> col Stone (5.6 + 1.6 * grain 86 x y)
  TSpikes
    | abs (fromIntegral (x `mod` 16) - 7.5) < (0.6 + fromIntegral y / 22 :: Float) -> col Grey (6 + 5 * (if x `mod` 16 < 8 then 1 else 0) + grain 87 x y - (if y > 56 then 3 else 0))
    | otherwise -> 0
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

  TBoards       -> boards x y
  TCarpet
    | side < 3 || side `elem` [6, 7] -> col Gold (7 + 2 * grain 22 x y)
    | side > 7 && diamond `elem` [9, 10] -> col Gold (6 + 2 * grain 22 x y)
    | otherwise -> col Red (4.6 + (if diamond < 9 then 1.4 else 0) + 1.6 * grain 23 x y)
    where side = min x (63 - x); diamond = abs (2 * x - 63) `div` 2 + abs (2 * (y `mod` 32) - 31) `div` 2
  TLinen
    | y > 50 && y < 55 -> col Gold (8 + 2 * grain 24 x y)
    | otherwise -> col Bone (10.6 + 1.3 * sin (fromIntegral x * pi / 8) + 0.8 * grain 25 x y)
  TGoods        -> shelves False x y
  TBottles      -> shelves True x y
  TRack         -> rack x y
  TGlass        -> stained x y
  where
    -- How far from the middle, and where among the holes for spikes.
    out = max (abs (fromIntegral x - 31.5)) (abs (fromIntegral y - 31.5)) :: Float
    r = sqrt ((fromIntegral x - 31.5) ^ (2 :: Int) + (fromIntegral y - 31.5) ^ (2 :: Int)) :: Float
    hx = (x + 5) `mod` 8; hy = (y + 5) `mod` 8

-- | Floorboards, four to a tile, with staggered ends.
boards :: Int -> Int -> Word8
boards x y
  | lx == 0 || ly == 0 = col Brown 1.6
  | lx `elem` [3, 13] && ly `elem` [2, 62] = col Grey 4
  | otherwise = col Brown (5.4 + 1.8 * hash 84 board 0 + 3.4 * (noise 85 32 (fromIntegral x / 2) (fromIntegral (abs (32 - y)) / 9) - 0.5) + 1.3 * grain 26 x y)
  where
    (board, lx) = x `quotRem` 16
    ly = (y + 27 * board) `mod` 64

-- | Three shelves of things for sale, or of drink.
shelves :: Bool -> Int -> Int -> Word8
shelves drink x y
  | x < 2 || x > 61 = wood Brown 5 x y
  | ly >= 18 || y == 63 = wood Brown (if ly == 18 then 8 else 5.5) y x
  | otherwise = maybe (col Brown (1.6 + 0.8 * grain 27 x y - (if ly < 3 then 0.8 else 0))) id thing
  where
    (row, ly) = y `quotRem` 21
    (slot, lx) = (x - 2) `quotRem` 10
    up = 17 - ly                                     -- texels above the shelf
    off = abs (fromIntegral lx - 4.5) :: Float
    pick = hash (if drink then 86 else 87) slot row
    shine = if lx == 3 then 3.5 else if lx > 6 then -1.6 else 0
    ramp = [Teal, Red, Leaf, Violet, Gold, Blue] !! hashI 6 88 slot row
    solid r b = Just (col r (b + shine + grain 28 x y))
    thing
      | pick < 0.12 = Nothing
      | drink && pick < 0.7 || not drink && pick < 0.45 =            -- a bottle
          if up < 8 && off < 3.6 then solid ramp 6 else if up < 12 && off < 1.6 then solid ramp 7 else if up < 14 && off < 1.6 then solid Brown 9 else Nothing
      | drink = if up < 7 && off < 3 then solid Grey 8 else if up `elem` [2 .. 5] && lx == 8 then solid Grey 6 else Nothing  -- a tankard
      | pick < 0.7 = if up < 9 && off < 4.6 then solid Tan (if up == 5 || off > 4 then 4 else 7) else Nothing  -- a box
      | pick < 0.86 = if fromIntegral up < 9 - off * off * 0.25 then solid Bone 7 else if up < 11 && off < 1.6 then solid Bone 5 else Nothing  -- a sack
      | otherwise = if up < 9 && off < 4.4 - 0.25 * abs (fromIntegral up - 4) then solid Stone 8 else Nothing  -- a pot

-- | Weapons hung on a boarded wall.
rack :: Int -> Int -> Word8
rack x y
  | min x (63 - x) < 2 || y < 2 || y > 61 = wood Brown 7 x y
  | otherwise = maybe (if y `elem` [16, 17, 18, 44, 45, 46] then wood Brown (if y `elem` [16, 44] then 8 else 5) y x else col Brown (2.6 + 0.8 * grain 29 x y - (if x `mod` 12 == 0 then 1.4 else 0))) id hung
  where
    (slot, lx) = x `quotRem` 16
    off = abs (2 * lx - 15)                          -- half texels from the middle
    metal b = Just (col Grey (b + (if lx < 8 then 2.4 else -1) + grain 30 x y))
    grip = Just (col Brown (6 + (if odd y then 1.5 else 0)))
    hung = case slot of
      1 | (2 * lx - 15) ^ (2 :: Int) + (2 * (y - 15)) ^ (2 :: Int) < 130 -> metal (if lx `mod` 4 == 0 then 4 else 7)
        | off < 3 && y > 15 && y < 54 -> grip
      2 | off < 4 && y > 18 && y < 36 -> metal 8
        | off < 9 && y `elem` [36, 37] -> Just (col Gold 9)
        | off < 4 && y > 37 && y < 46 -> grip
      n | n /= 1, n /= 2, off < (if y < 10 then 2 else 4) && y > 6 && y < 44 -> metal 8
        | n /= 1, n /= 2, off < 12 && y `elem` [44, 45] -> Just (col (if n == 0 then Gold else Grey) 8)
        | n /= 1, n /= 2, off < 4 && y > 45 && y < 56 -> grip
      _ -> Nothing

-- | A pointed window of coloured glass, with a flame in the middle.
stained :: Int -> Int -> Word8
stained x y
  | outside > 0 = ashlar x y
  | outside > -3 = col Stone (8 + 2 * grain 31 x y)
  | lead = col Grey 2
  | flame < 1 = col Fire (13 - 6 * flame)
  | flame < 1.7 = col Gold 11
  | otherwise = col ([Blue, Violet, Blue, Teal, Red] !! hashI 5 89 cx cy) (8 + 3 * hash 90 cx cy + 1.4 * grain 32 x y)
  where
    fx = fromIntegral x - 31.5; fy = fromIntegral y :: Float
    -- Texels outside the opening: straight sides under two crossing arcs.
    outside | fy > 26 = max (abs fx - 24) (fy - 60)
            | otherwise = sqrt ((abs fx + 8) ^ (2 :: Int) + (fy - 26) ^ (2 :: Int)) - 32
    (cx, cy) = ((x + y) `div` 10, (x - y + 64) `div` 10)
    lead = (x + y) `mod` 10 == 0 || (x - y + 64) `mod` 10 == 0 || x `elem` [31, 32] && flame >= 1.7
    flame = let t = (fy - 24) / 22 in if t < 0 || t > 1 then 9 else abs fx / (0.5 + 8.5 * t * sqrt (max 0 (1.02 - t)) * 1.6)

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

-- | Iron bars, flat ones across them, and points at the bottom.
bars :: Int -> Int -> Word8
bars x y
  | y > 57 = if abs (bx - 1.5) < fromIntegral (64 - y) / 3 then col Grey (7 - bx) else 0
  | y `mod` 16 < 3 = if bx < 4 && y `mod` 16 == 1 && bx >= 1 && bx < 3 then col Grey 12 else col Grey (6.5 + grain 83 x y - 1.5 * fromIntegral (y `mod` 16))
  | bx < 4 = col Grey (8 - 1.6 * bx + 1.2 * grain 84 x y)
  | otherwise = 0
  where bx = fromIntegral ((x - 2) `mod` 10) :: Float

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
