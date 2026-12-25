-- | The software renderer's core: a 320x200 paletted framebuffer with a depth
-- buffer, perspective-correct textured triangles, and flat 2D drawing.
module Daggerhask.Raster
  ( Frame (..), newFrame, clearFrame, screenW, screenH, focalX, focalY
  , Shade (..), V6 (..), drawTri, drawLine, tintLine, tintSpot
  , putPx, readPx, fillRect, dimRect, blit, drawText, drawTextShadow, drawCentered
  ) where

import Control.Monad (forM_, when)
import qualified Data.Vector.Storable.Mutable as SM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Bits ((.&.), shiftR)
import Data.Word (Word8)
import GHC.Float (castFloatToWord32)

import Daggerhask.Font
import Daggerhask.Noise (ffloor)
import Daggerhask.Palette
import Daggerhask.Texture (Texture (..), ripAt)

screenW, screenH :: Int
screenW = 320
screenH = 200

-- | Focal lengths. They differ because 320x200 was shown at 4:3, so pixels
-- are 1.2 times as tall as they are wide.
focalX, focalY :: Float
focalX = 220
focalY = focalX / 1.2

data Frame = Frame
  { fColor :: !(SM.IOVector Word8)
  , fDepth :: !(UM.IOVector Float)  -- ^ 1/z; 0 means nothing drawn yet
  }

newFrame :: IO Frame
newFrame = Frame <$> SM.replicate (screenW * screenH) 1 <*> UM.replicate (screenW * screenH) 0

clearFrame :: Frame -> Word8 -> IO ()
clearFrame (Frame c d) colour = SM.set c colour >> UM.set d 0

-- | Per-scene shading: ambient multiplier, fog table, and fog range.
data Shade = Shade
  { shAmbient :: !Float
  , shFog :: !(U.Vector Word8)
  , shNear :: !Float
  , shFar :: !Float
  }

-- | Camera-space position, texel coordinates, and light (0..1).
data V6 = V6 !Float !Float !Float !Float !Float !Float

nearZ :: Float
nearZ = 0.08

-- | Draw one triangle; texel 0 is transparent.
drawTri :: Frame -> Shade -> Texture -> V6 -> V6 -> V6 -> IO ()
drawTri fr sh tex a@(V6 ax ay az _ _ _) b@(V6 bx by bz _ _ _) c@(V6 cx cy cz _ _ _)
  | az < nearZ && bz < nearZ && cz < nearZ = pure ()
  | out (ax - az * kx) (bx - bz * kx) (cx - cz * kx) = pure ()
  | out (-ax - az * kx) (-bx - bz * kx) (-cx - cz * kx) = pure ()
  | out (ay - az * ky) (by - bz * ky) (cy - cz * ky) = pure ()
  | out (-ay - az * ky) (-by - bz * ky) (-cy - cz * ky) = pure ()
  | az >= nearZ && bz >= nearZ && cz >= nearZ = fillTri fr sh tex a b c
  | otherwise = case clipNear [a, b, c] of
      (p : ps) -> sequence_ (zipWith (fillTri fr sh tex p) ps (drop 1 ps))
      [] -> pure ()
  where
    kx = fromIntegral screenW / 2 / focalX
    ky = fromIntegral screenH / 2 / focalY
    out p q r = p > 0 && q > 0 && r > 0

clipNear :: [V6] -> [V6]
clipNear vs = concat (zipWith edge vs (drop 1 vs ++ take 1 vs))
  where
    edge (V6 x y z u v l) q@(V6 x' y' z' u' v' l')
      | inP && inQ = [q]
      | inP = [cut]
      | inQ = [cut, q]
      | otherwise = []
      where
        inP = z >= nearZ
        inQ = z' >= nearZ
        t = (nearZ - z) / (z' - z)
        m i j = i + (j - i) * t
        cut = V6 (m x x') (m y y') nearZ (m u u') (m v v') (m l l')

fillTri :: Frame -> Shade -> Texture -> V6 -> V6 -> V6 -> IO ()
fillTri (Frame cbuf dbuf) (Shade amb fog fnear ffar) (Texture tw th pix rip)
        (V6 ax ay az au av al) (V6 bx by bz bu bv bl) (V6 cx cy cz cu cv cl)
  | abs det < 1e-4 = pure ()
  | otherwise = rows (max 0 (up yTop)) 
  where
    hw = fromIntegral screenW / 2; hh = fromIntegral screenH / 2
    !ia = 1 / az; !ib = 1 / bz; !ic = 1 / cz
    !x0 = hw + focalX * ax * ia; !y0 = hh - focalY * ay * ia
    !x1 = hw + focalX * bx * ib; !y1 = hh - focalY * by * ib
    !x2 = hw + focalX * cx * ic; !y2 = hh - focalY * cy * ic
    !det = (x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0)
    gradX p q r = ((q - p) * (y2 - y0) - (r - p) * (y1 - y0)) / det
    gradY p q r = ((r - p) * (x1 - x0) - (q - p) * (x2 - x0)) / det
    !zx = gradX ia ib ic; !zy = gradY ia ib ic
    !u0 = au * ia; !ux = gradX u0 (bu * ib) (cu * ic); !uy = gradY u0 (bu * ib) (cu * ic)
    !v0 = av * ia; !vx = gradX v0 (bv * ib) (cv * ic); !vy = gradY v0 (bv * ib) (cv * ic)
    !l0 = al * ia; !lx = gradX l0 (bl * ib) (cl * ic); !ly = gradY l0 (bl * ib) (cl * ic)
    !yTop = min y0 (min y1 y2)
    !yBot = max y0 (max y1 y2)
    !lastRow = min (screenH - 1) (up yBot - 1)
    -- First pixel whose centre is at or past the coordinate.
    up :: Float -> Int
    up v = negate (ffloor (0.5 - max (-1e6) (min 1e6 v)))
    !fogScale = fromIntegral (tableLevels - 1) / (ffar - fnear) :: Float
    !lightScale = amb * fromIntegral (tableLevels - 1) :: Float

    rows !y
      | y > lastRow = pure ()
      | otherwise = do
          let !yc = fromIntegral y + 0.5
              cross ya xa yb xb lo hi k
                | (ya <= yc && yb > yc) || (yb <= yc && ya > yc) =
                    let x = xa + (xb - xa) * (yc - ya) / (yb - ya) in k (min lo x) (max hi x)
                | otherwise = k lo hi
              {-# INLINE cross #-}
          cross y0 x0 y1 x1 1e9 (-1e9) $ \lo1 hi1 ->
            cross y1 x1 y2 x2 lo1 hi1 $ \lo2 hi2 ->
              cross y2 x2 y0 x0 lo2 hi2 $ \lo hi -> when (lo < hi) $ do
                let !xs = max 0 (up lo)
                    !xe = min (screenW - 1) (up hi - 1)
                    !dx = fromIntegral xs + 0.5 - x0
                    !dy = yc - y0
                    !base = y * screenW
                spanLoop (base + xs) (base + xe)
                  (ia + dx * zx + dy * zy) (u0 + dx * ux + dy * uy)
                  (v0 + dx * vx + dy * vy) (l0 + dx * lx + dy * ly)
          rows (y + 1)

    !plain = U.null rip
    -- Which shrunken copy suits a pixel this many texels across: the power of
    -- two at or below it, read from the exponent bits. Rounding down keeps
    -- walls crisp at the cost of a little shimmer.
    shrink :: Float -> Int
    shrink f = max 0 (min 6 (fromIntegral (castFloatToWord32 f `shiftR` 23) - 127))
    {-# INLINE shrink #-}

    spanLoop :: Int -> Int -> Float -> Float -> Float -> Float -> IO ()
    spanLoop !i !end !iz !uz !vz !lz
      | i > end = pure ()
      | otherwise = do
          old <- UM.unsafeRead dbuf i
          when (iz > old) $ do
            let !z = 1 / iz
                !u = uz * z; !v = vz * z
                !tu = ffloor u .&. (tw - 1)
                !tv = ffloor v .&. (th - 1)
                -- One texel per pixel would make moire of distant shingles, so
                -- see how far u and v move from this pixel to the next.
                !lu = shrink (z * max (abs (ux - u * zx)) (abs (uy - u * zy)))
                !lv = shrink (z * max (abs (vx - v * zx)) (abs (vy - v * zy)))
                !texel | plain = U.unsafeIndex pix (tv * tw + tu)
                       | otherwise = U.unsafeIndex rip (ripAt lv tv * 128 + ripAt lu tu)
            when (texel /= 0) $ do
              let !li = max 0 (min (tableLevels - 1) (truncate (lz * z * lightScale)))
                  !fi = max 0 (min (tableLevels - 1) (truncate ((z - fnear) * fogScale)))
                  !lit = U.unsafeIndex lightTable (li * 256 + fromIntegral texel)
              SM.unsafeWrite cbuf i (U.unsafeIndex fog (fi * 256 + fromIntegral lit))
              UM.unsafeWrite dbuf i iz
          spanLoop (i + 1) end (iz + zx) (uz + ux) (vz + vx) (lz + lx)

-- | Draw a line one pixel wide in a single colour, for things so thin that
-- triangles would miss every pixel. Nothing right before the eye is drawn.
drawLine :: Frame -> Shade -> Word8 -> V6 -> V6 -> IO ()
drawLine fr@(Frame cbuf dbuf) (Shade amb fog fnear ffar) colour a@(V6 _ _ _ _ _ al) b@(V6 _ _ _ _ _ bl) =
  alongLine fr a b $ \i iz t -> do
    let level v = max 0 (min (tableLevels - 1) (truncate (v * fromIntegral (tableLevels - 1)))) :: Int
        lit = U.unsafeIndex lightTable (level ((al + (bl - al) * t) * amb) * 256 + fromIntegral colour)
    SM.unsafeWrite cbuf i (U.unsafeIndex fog (level ((1 / iz - fnear) / (ffar - fnear)) * 256 + fromIntegral lit))
    UM.unsafeWrite dbuf i iz

-- | Tint what is behind a line one pixel wide, through some level of a fog
-- table. It hides nothing, so whatever is drawn later may still be behind it.
tintLine :: Frame -> U.Vector Word8 -> Int -> V6 -> V6 -> IO ()
tintLine fr tint level a b =
  alongLine fr a b $ \i _ _ -> SM.unsafeModify (fColor fr) (\c -> U.unsafeIndex tint (level * 256 + fromIntegral c)) i

-- | The same for a little square, so many metres wide but at most three pixels.
tintSpot :: Frame -> U.Vector Word8 -> Int -> Float -> V6 -> IO ()
tintSpot (Frame cbuf dbuf) tint level width (V6 cx cy cz _ _ _) = when (cz >= 1) $
  forM_ [y0 .. y0 + size - 1] $ \y -> forM_ [x0 .. x0 + size - 1] $ \x -> when (x >= 0 && y >= 0 && x < screenW && y < screenH) $ do
    let i = y * screenW + x
    old <- UM.unsafeRead dbuf i
    when (1 / cz > old) $ SM.unsafeModify cbuf (\c -> U.unsafeIndex tint (level * 256 + fromIntegral c)) i
  where
    size = max 1 (min 3 (round (width * focalX / cz))) :: Int
    x0 = ffloor (fromIntegral screenW / 2 + focalX * cx / cz) - size `div` 2
    y0 = ffloor (fromIntegral screenH / 2 - focalY * cy / cz) - size `div` 2

-- | Visit the pixels of a line that nothing nearer covers: which each is, 1/z
-- there and how far along it is.
alongLine :: Frame -> V6 -> V6 -> (Int -> Float -> Float -> IO ()) -> IO ()
alongLine (Frame _ dbuf) (V6 ax ay az _ _ _) (V6 bx by bz _ _ _) visit
  | az < 1 || bz < 1 = pure ()
  | otherwise = forM_ [0 .. n] $ \k -> do
      let t = fromIntegral k / fromIntegral n
          along p q = p + (q - p) * t
          x = ffloor (along x0 x1); y = ffloor (along y0 y1)
          i = y * screenW + x
          iz = along (1 / az) (1 / bz)
      when (x >= 0 && y >= 0 && x < screenW && y < screenH) $ do
        old <- UM.unsafeRead dbuf i
        when (iz > old) (visit i iz t)
  where
    x0 = fromIntegral screenW / 2 + focalX * ax / az; y0 = fromIntegral screenH / 2 - focalY * ay / az
    x1 = fromIntegral screenW / 2 + focalX * bx / bz; y1 = fromIntegral screenH / 2 - focalY * by / bz
    n = max 1 (ceiling (max (abs (x1 - x0)) (abs (y1 - y0)))) :: Int
{-# INLINE alongLine #-}

putPx :: Frame -> Int -> Int -> Word8 -> IO ()
putPx fr x y c
  | x < 0 || y < 0 || x >= screenW || y >= screenH = pure ()
  | otherwise = SM.unsafeWrite (fColor fr) (y * screenW + x) c

readPx :: Frame -> Int -> Int -> IO Word8
readPx fr x y = SM.read (fColor fr) (y * screenW + x)

fillRect :: Frame -> Int -> Int -> Int -> Int -> Word8 -> IO ()
fillRect fr x y w h c = forM_ [y .. y + h - 1] $ \j -> forM_ [x .. x + w - 1] $ \i -> putPx fr i j c

-- | Darken a rectangle through the light table (level 0..31).
dimRect :: Frame -> Int -> Int -> Int -> Int -> Int -> IO ()
dimRect fr x y w h level =
  forM_ [max 0 y .. min screenH (y + h) - 1] $ \j -> forM_ [max 0 x .. min screenW (x + w) - 1] $ \i ->
    SM.modify (fColor fr) (\p -> lightTable U.! (level * 256 + fromIntegral p)) (j * screenW + i)

-- | Copy an image to the screen, skipping transparent texels.
blit :: Frame -> Int -> Int -> Texture -> IO ()
blit fr x0 y0 (Texture w h pix _) =
  forM_ [max 0 (-y0) .. min h (screenH - y0) - 1] $ \j ->
    forM_ [max 0 (-x0) .. min w (screenW - x0) - 1] $ \i -> do
      let c = U.unsafeIndex pix (j * w + i)
      when (c /= 0) $ SM.unsafeWrite (fColor fr) ((y0 + j) * screenW + x0 + i) c

drawText :: Frame -> Int -> Int -> Word8 -> String -> IO ()
drawText _ _ _ _ [] = pure ()
drawText fr x y c (ch : rest) = do
  let (dots, adv) = glyph ch
  forM_ dots $ \(i, j) -> putPx fr (x + i) (y + j) c
  drawText fr (x + adv) y c rest

drawTextShadow :: Frame -> Int -> Int -> Word8 -> String -> IO ()
drawTextShadow fr x y c s = drawText fr (x + 1) (y + 1) 1 s >> drawText fr x y c s

drawCentered :: Frame -> Int -> Word8 -> String -> IO ()
drawCentered fr y c s = drawTextShadow fr ((screenW - textWidth s) `div` 2) y c s
