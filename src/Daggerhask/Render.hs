-- | Draws the 3D view: level geometry, doors, billboards, birds and sky.
module Daggerhask.Render (Assets, loadAssets, preload, art, renderView, gait, daylight) where

import Control.Monad (forM_, when)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Map.Lazy as ML
import qualified Data.Vector as V
import qualified Data.Vector.Storable.Mutable as SM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Bits ((.&.))
import Data.Word (Word8)

import Daggerhask.Birds
import Daggerhask.Game
import Daggerhask.Noise (ffloor)
import Daggerhask.Palette
import Daggerhask.Raster
import Daggerhask.Sprites
import Daggerhask.Dungeon (CryptSpec (..))
import Daggerhask.Texture
import Daggerhask.World

-- | Lazily built images.
data Assets = Assets
  { asSprites :: ML.Map Sprite Texture
  , asSkies :: V.Vector Texture
  , asFogs :: V.Vector (U.Vector Word8)
  , asDark :: U.Vector Word8
  , asGlooms :: V.Vector (U.Vector Word8)  -- ^ by a crypt's theme
  }

loadAssets :: Assets
loadAssets = Assets
  { asSprites = ML.fromList [ (s, sprite s) | s <- allSprites ]
  , asSkies = V.fromList (map skyTexture kinds)
  , asFogs = V.fromList (map (fogTable . hazeOf) kinds)
  , asDark = fogTable (0, 0, 0)
  , asGlooms = V.fromList (map (fogTable . gloomOf) [minBound .. maxBound])
  }
  where kinds = [minBound .. maxBound]

-- | Independent actions that each force some assets, to run at startup.
preload :: Assets -> [IO ()]
preload a =
  [ force t | t <- V.toList (asSkies a) ]
  ++ [ V.mapM_ (`seq` pure ()) (asFogs a V.++ asGlooms a) >> (asDark a `seq` lightTable `seq` pure ()), V.mapM_ force textures ]
  ++ [ mapM_ force ts | ts <- splitEvery 12 (ML.elems (asSprites a)) ]
  ++ [mapM_ (force . castFrame) [0 .. castFrames - 1]]
  ++ [ mapM_ (\i -> force (weaponFrame w (Swung d i))) [0 .. weaponFrames - 1] | w <- [minBound .. maxBound], d <- [minBound .. maxBound] ]
  ++ [ mapM_ (\w -> force (weaponFrame w pose)) [minBound .. maxBound] | pose <- AtRest : map Guarding [0 .. guardFrames - 1] ]
  where
    force t = tPix t `seq` tRip t `seq` pure ()
    splitEvery _ [] = []
    splitEvery n xs = let (p, q) = splitAt n xs in p : splitEvery n q

art :: Assets -> Sprite -> Texture
art a s = ML.findWithDefault (sprite s) s (asSprites a)

-- | Which way a creature on the move goes, as seen from somewhere.
gait :: (Float, Float) -> Mob -> Motion
gait (x, z) m
  | c > 0.7 = Walk
  | c < -0.7 = Flee
  | off > 0 = Pass
  | otherwise = PassRight
  where
    off = sin turn
    c = cos turn
    turn = mbYaw m - atan2 (x - mbX m) (z - mbZ m)

-- | Ambient light and sky for the time of day.
daylight :: Game -> (Float, SkyKind)
daylight g
  | h < 5 || h > 21 = (night, SkyNight)
  | h < 7.5 = (ramp ((h - 5) / 2.5), if h < 5.7 then SkyNight else SkyDusk)
  | h > 18.5 = (ramp ((21 - h) / 2.5), if h > 20.3 then SkyNight else SkyDusk)
  | otherwise = (1, SkyDay)
  where
    h = snd (timeOfDay (gClock g)) / 60
    night = 0.34
    ramp t = night + (1 - night) * t

data Cam = Cam { cX, _cY, cZ, cSinY, cCosY, cSinP, cCosP :: !Float }

toCam :: Cam -> Float -> Float -> Float -> Float -> Float -> Float -> V6
toCam (Cam ex ey ez sy cy sp cp) x y z u v l =
  let dx = x - ex; dy = y - ey; dz = z - ez
      f = dx * sy + dz * cy
  in V6 (dx * cy - dz * sy) (dy * cp - f * sp) (f * cp + dy * sp) u v l
{-# INLINE toCam #-}

renderView :: Assets -> World -> Frame -> Float -> Game -> IO ()
renderView assets world fr time g = do
  -- What is too far off to draw is lost in the gloom.
  clearFrame fr (if gArea g == Crypt then U.last (shFog shade) else 1)
  forM_ visible $ \c -> drawChunk (chTex c) (chData c)
  V.imapM_ drawDoor (lvDoors lv)
  mapM_ drawLever (lvLevers lv)
  V.imapM_ drawTrap (lvTraps lv)
  forM_ (lvPropsNear lv (plX p) (plZ p) viewDist) $ \(Prop s x y z w h) -> case s of
    STorch _ -> billboard (STorch (flicker x)) x y z w h 1.6
    SHearth _ -> billboard (SHearth (flicker x)) x y z w h 2
    SFire _ -> billboard (SFire (flicker x)) x y z w h 2
    SCandle _ -> billboard (SCandle (flicker (x + 3 * z))) x y z w h 1.3
    SCandles _ -> billboard (SCandles (flicker (x + 3 * z))) x y z w h 1.3
    SLamp _ -> billboard (SLamp (flicker (x + 3 * z))) x y z w h 1.3
    SCrystal -> billboard s x y z w h 1
    _ -> billboard s x y z w h (case gArea g of Wilds -> 0.95; Crypt -> 0.6; Indoors -> 0.85)
  forM_ (M.findWithDefault [] (gArea g) (gItems g)) $ \(Item l x y z) -> case l of
    LootGold _ -> billboard SGold x (afloat (x, y, z)) z 0.7 0.7 0.9
    LootPotion -> billboard SPotion x (afloat (x, y, z)) z 0.6 0.6 0.9
    LootRelic -> billboard SRelic x (y + 0.5 + 0.08 * sin (time * 2)) z 0.8 0.8 1.2
  forM_ (M.findWithDefault [] (gArea g) (gMobs g)) drawMob
  -- Bolts kindle small in the hand and swell to full size as they leave it.
  forM_ (gShots g) $ \s -> do
    let size = 0.6 * min 1 (0.3 + 5 * (shotLife - shLife s))
    billboard ((case shSpell s of Frostbind -> SFrost; _ -> SFire) (flicker (shX s))) (shX s) (shY s - size / 2) (shZ s) size size 2
  when outdoors $ mapM_ drawBird (birdsNear (gClock g) (plX p) (plZ p)) >> drawSky
  where
    p = gPlayer g
    lv = level world (gArea g)
    outdoors = gArea g == Wilds
    (ambient, skyKind) = daylight g
    shade | outdoors = Shade ambient (asFogs assets V.! fromEnum skyKind) 45 viewDist
          | gArea g == Indoors = Shade (0.8 + 0.25 * ambient) (asDark assets) 6 40  -- a little daylight gets in
          | otherwise = Shade 1.1 (asGlooms assets V.! fromEnum (csTheme (wSpec world))) 3 viewDist
    viewDist = if outdoors then 170 else 30
    eyeAt = min (lvCeil lv (plX p) (plY p) (plZ p) - 0.15) (plY p + eyeHeight + 0.05 * sin (plBob p))
    cam = Cam (plX p) eyeAt (plZ p) (sin (plYaw p)) (cos (plYaw p)) (sin (plPitch p)) (cos (plPitch p))
    flicker x = ffloor (time * 7 + x) `mod` 2

    -- Could a disc on the ground plane be on screen? Pitch widens the view.
    inView x z r = f > -r && f < viewDist + r && abs s < max 0 f * spread + r * 1.6 && (r > 4 || f < viewDist)
      where
        dx = x - cX cam; dz = z - cZ cam
        f = dx * cSinY cam + dz * cCosY cam
        s = dx * cCosY cam - dz * cSinY cam
    spread = 0.75 / max 0.2 (cCosP cam - 0.55 * abs (cSinP cam))
    -- Nearest first, so the depth test rejects hidden pixels early.
    visible = sortOn (\c -> (chX c - plX p) ^ (2 :: Int) + (chZ c - plZ p) ^ (2 :: Int))
                (filter (\c -> inView (chX c) (chZ c) (chRadius c)) (lvChunksNear lv (plX p) (plZ p) viewDist))

    drawChunk texs dat = go 0
      where
        n = U.length texs
        go !i | i >= n = pure ()
              | otherwise = do
                  let o = i * 18
                      vert k = toCam cam (at k) (at (k + 1)) (at (k + 2)) (at (k + 3)) (at (k + 4)) (at (k + 5))
                      at = U.unsafeIndex dat
                  drawTri fr shade (V.unsafeIndex textures (U.unsafeIndex texs i)) (vert o) (vert (o + 6)) (vert (o + 12))
                  go (i + 1)

    quadAt = panelAt 0
    -- With the top so many texels down the picture.
    panelAt top tex = pieceAt top (fromIntegral (tH tex)) tex
    -- With only some of its rows.
    pieceAt top bottom tex (x0, z0) (x1, z1) y0 y1 l = do
      let w = fromIntegral (tW tex) - 0.02; h = bottom - 0.02
          a = toCam cam x0 y0 z0 0.01 h l; b = toCam cam x1 y0 z1 w h l
          c = toCam cam x1 y1 z1 w (top + 0.01) l; d = toCam cam x0 y1 z0 0.01 (top + 0.01) l
      drawTri fr shade tex a b c
      drawTri fr shade tex a c d

    billboard s x y z w h l = when (inView x z w) $
      let ox = cCosY cam * w / 2; oz = -(cSinY cam) * w / 2
      in quadAt (art assets s) (x - ox, z - oz) (x + ox, z + oz) y (y + h) l

    drawDoor i d = when (inView (dX d) (dZ d) (dHalf d)) $ case dMake d of
      Hinged ->
        let (ux, uz) = if dSpansX d then (cos a, sin a) else (sin a, cos a)
        in quadAt (V.unsafeIndex textures (fromEnum TDoor)) (hx, hz) (hx + ux * len, hz + uz * len) (dY d) (dY d + dHeight d) 0.75
      -- The bars go up into the ceiling, all but the points.
      Portcullis ->
        let up = 0.92 * doorOpenness g i
            far = if dSpansX d then (hx + len, hz) else (hx, hz + len)
        in panelAt (up * 64) (V.unsafeIndex textures (fromEnum TBars)) (hx, hz) far (dY d + up * dHeight d) (dY d + dHeight d) 0.85
      Flood ts | sunk < floodDepth -> forM_ ts $ \(Tri t v0 v1 v2) ->
                   let low (Vtx x y z u v l) = toCam cam x (y - sunk) z u v l
                   in drawTri fr shade (V.unsafeIndex textures (fromEnum t)) (low v0) (low v1) (low v2)
               | otherwise -> pure ()
        where sunk = floodDepth * doorOpenness g i
      -- True Sight picks out the ones still hidden.
      Secret into ts -> forM_ ts $ \(Tri t v0 v1 v2) ->
        let glow = if plSight p && M.notMember i (gDoors g) then 0.5 + 0.2 * sin (time * 4) else 0
            turned (Vtx x y z u v l)
              | dSpansX d = let s = x - hx in toCam cam (hx + s * cos a) y (z + fromIntegral into * s * sin a) u v (l + glow)
              | otherwise = let s = z - hz in toCam cam (x + fromIntegral into * s * sin a) y (hz + s * cos a) u v (l + glow)
        in drawTri fr shade (V.unsafeIndex textures (fromEnum t)) (turned v0) (turned v1) (turned v2)
      where
        -- Doors hinge on one jamb.
        a = doorOpenness g i * 1.45
        len = 2 * dHalf d
        (hx, hz) = if dSpansX d then (dX d - dHalf d, dZ d) else (dX d, dZ d - dHalf d)

    drawTrap i t = do
      let s = M.findWithDefault rearm i (gTraps g)
          up = spikesOut s
          x = tpX t; y = tpY t; z = tpZ t
      -- The plate goes down underfoot, and True Sight picks it out.
      when (plSight p && inView x z 1) $ do
        let tex = V.unsafeIndex textures (fromEnum (case tpMake t of Spikes -> TSpikePlate; Spitter {} -> TPlate))
            corner a b = toCam cam (x + a * 0.625) (y + 0.02) (z + b * 0.625) (32 + 16 * a) (32 + 16 * b) (1.5 + 0.2 * sin (time * 4))
        drawTri fr shade tex (corner (-1) (-1)) (corner 1 (-1)) (corner 1 1)
        drawTri fr shade tex (corner (-1) (-1)) (corner 1 1) (corner (-1) 1)
      case tpMake t of
        Spikes -> when (up > 0 && inView x z 1) $ forM_ [-0.46875, -0.15625, 0.15625, 0.46875] $ \o -> do
          let tex = V.unsafeIndex textures (fromEnum TSpikes)
          pieceAt 0 (64 * up) tex (x - 0.625, z + o) (x + 0.625, z + o) y (y + 0.95 * up) 1
          pieceAt 0 (64 * up) tex (x + o, z - 0.625) (x + o, z + 0.625) y (y + 0.95 * up) 0.8
        Spitter fx fy fz spansX -> when (inView fx fz 0.6) $ do
          let (ox, oz) = if spansX then (0.55, 0) else (0, 0.55)
              lit = s < 0.9
          quadAt (art assets (SFace lit)) (fx - ox, fz - oz) (fx + ox, fz + oz) (fy - 0.4) (fy + 0.7) (if lit then 1.5 else 0.95)

    drawLever l = when (inView (leX l) (leZ l) 0.4) $
      let (ox, oz) = if leSpansX l then (0.3, 0) else (0, 0.3)
      in quadAt (art assets (SLever (M.member (leDoor l) (gDoors g)))) (leX l - ox, leZ l - oz) (leX l + ox, leZ l + oz) (leY l + 0.7) (leY l + 1.9) 1.1

    -- Things in water float, or they could not be seen.
    afloat q@(_, y, _) = y + max 0 (waterOver world g q - 0.12)

    drawMob m
      -- A waiting mimic looks like any other gold, but for the odd blink.
      | l == LMimic && mbState m == Calm = billboard (SLure lure) (mbX m) ground (mbZ m) 0.7 0.7 (if lure == 2 then 1.4 else 0.9)
      | Frozen _ <- mbState m = billboard (SIce look) (mbX m) (ground + hover) (mbZ m) w h 1.2
      | otherwise = billboard look (mbX m) (ground + hover) (mbZ m) w h (case l of LWraith -> 1.1; LWolf -> 1.6; _ -> 0.85)
      where
        l = mbLook m
        look | Just a <- actorOf l = (if mbCharged m && lively then SCharged else id) (acting a)
             | otherwise = SMob l frame
        -- Not reeling or frozen either, when there is a fire to see instead.
        lively = case mbState m of Dead -> False; Reeling _ -> False; Frozen _ -> False; _ -> True
        lure | revealed g m = 2
             | fracOf (time / 4 + mbX m) < 0.09 = 1
             | otherwise = 0
        ground = if mbState m == Dead || l == LMimic && mbState m == Calm then afloat (mobAt m) else mbY m
        hover = if l == LWraith && mbState m /= Dead then 0.12 + 0.08 * sin (mbAnim m * 2) else 0
        (w, h) | Just a <- actorOf l = (actorSpan a, actorSpan a)
               | l == LMimic = (1.1, 1.1)
               | mbState m == Dead = (2, 0.5)
               | otherwise = (1, 2)
        -- Frames follow the clock of whatever a creature is doing, so that its
        -- blade or teeth arrive with the blow. Far away, a smaller picture will do.
        acting a = SActor a motion (max 0 (min (motionFrames motion - 1) i)) size
          where
            (motion, i) = case mbState m of
              _ | Just t <- casting off m -> if t < 0 then raised (-t) else swung t
              _ | chanting off m -> standing
              -- Wolves that dare not stay are off, and so are those that have bitten.
              Calm | l == LWolf && not (wolvesBold g) -> running
              Striking t | l == LWolf -> if t < wolfRetreat then running else swung (0.4 + wolfRetreat - t)
              Calm -> standing
              Winding t -> raised t
              Striking t -> swung (0.5 - t)
              Reeling t -> (Stagger, length (takeWhile (< reelTime - t) [0.08, 0.35, 0.5, 0.9]))
              Dead -> (Fall, ffloor (mbAnim m * 10))
              -- With its visor open, or it could not have been frozen.
              Frozen _ | a == Ironbound -> (Stagger, motionFrames Stagger - 1)
              _ -> running
            off = sqrt ((mbX m - cX cam) ^ (2 :: Int) + (mbZ m - cZ cam) ^ (2 :: Int))
            standing = (Stand, ffloor (time * 3 + mbX m) `mod` motionFrames Stand)
            running | a == Wolf = (way, pose)
                    -- Backing away, with its eyes on the player.
                    | a == Gravecaller && way /= Walk = (Walk, motionFrames Walk - 1 - pose)
                    | otherwise = (Walk, pose)
              where
                way = gait (cX cam, cZ cam) m
                pose = ffloor (mbAnim m * pace) `mod` motionFrames Walk
            -- A gravecaller's blow starts as its rite does, but some way through.
            raised t = (Raise, ffloor ((1 - t / (if a == Gravecaller then riteTime else crWindUp (creature l))) * fromIntegral (motionFrames Raise)))
            swung t = (Swing, ffloor (t * 12))
            pace = case a of Warrior -> 10; Rat -> 16; Ghoul -> 8; Lich -> 7; Wolf -> 16; Wraith -> 7; Gravecaller -> 7; Ironbound -> 7  -- frames a second
            -- The first that is not much finer than the screen.
            size = length (takeWhile (> 1.4) (take (actorSizes - 1) (iterate (/ 2) (away * finest / focalY))))
            finest = fromIntegral (tW (art assets (SActor a motion 0 0))) / actorSpan a  -- texels to a metre
            away = (mbX m - cX cam) * cSinY cam + (mbZ m - cZ cam) * cCosY cam
        walking = [FWalkA, FIdle, FWalkB, FIdle] !! (ffloor (mbAnim m * 5) `mod` 4)
        frame = case mbState m of
          Dead -> FCorpse
          Winding _ -> FWindup
          Striking t | t > 0.2 -> FStrike
                     | otherwise -> FIdle
          Reeling _ -> FIdle
          Hunting -> walking
          Frozen _ -> walking  -- stopped in mid-stride, as its clock is
          Calm | LPatron _ <- l -> if fracOf (time / 9 + mbX m * 3) < 0.16 then FWindup else FIdle  -- having a drink
               | mbAnim m == 0 -> FIdle
               | l `elem` monsters -> FIdle
               | otherwise -> walking

    -- Two jointed wings, a body and a tail. The lines keep a bird whole when it
    -- is far off or seen edge on.
    drawBird b = when (depth (at 0 0 0) > 1) $ do
      forM_ [-1, 1] $ \side -> do
        let wing f r u = at f (side * r) u
            root f = wing f 0 0 light
            elbow f = wing f (0.45 * half * cos (bdInner b)) (0.45 * half * sin (bdInner b)) (light + 0.25 * bdInner b)
            tip = wing (-0.12 * half) (half * (0.45 * cos (bdInner b) + 0.55 * cos (bdOuter b))) (half * (0.45 * sin (bdInner b) + 0.55 * sin (bdOuter b))) (light + 0.25 * bdOuter b)
        tri (root (0.22 * half)) (elbow (0.28 * half)) (elbow (-0.16 * half))
        tri (root (0.22 * half)) (elbow (-0.16 * half)) (root (-0.24 * half))
        tri (elbow (0.28 * half)) tip (elbow (-0.16 * half))
        line (root 0) (elbow 0.06)
        line (elbow 0.06) tip
      let beak = at (0.5 * half) 0 0 light; rump = at (-0.4 * half) 0 0 light
      forM_ [(0.12 * half, 0), (0, 0.12 * half)] $ \(r, u) -> do
        tri beak (at 0 r u light) (at 0 (-r) (-u) light)
        tri rump (at 0 r u light) (at 0 (-r) (-u) light)
      tri (at (-0.2 * half) 0 0 light) (at (-0.7 * half) (0.16 * half) 0 light) (at (-0.7 * half) (-0.16 * half) 0 light)
      line beak rump
      where
        half = wingspan (bdFowl b) / 2
        light = 0.8
        plumage = case bdFowl b of Rook -> col Grey 2; Gull -> col Grey 14; Buzzard -> col Brown 5
        air = shade { shNear = 60, shFar = birdRange }
        tri = drawTri fr air (mkTexture 1 1 (\_ _ -> plumage))
        line = drawLine fr air plumage
        depth v = let V6 _ _ z _ _ _ = v 1 in z
        (sy, cy, sb, cb) = (sin (bdYaw b), cos (bdYaw b), sin (bdBank b), cos (bdBank b))
        -- So far ahead of its middle, to its right and above it.
        at f r u = let r' = r * cb + u * sb; u' = u * cb - r * sb
                   in toCam cam (bdX b + f * sy + r' * cy) (bdY b + u') (bdZ b + f * cy - r' * sy) 0 0

    -- Fill every pixel the world left empty by looking up its view direction.
    drawSky = do
      let sky = asSkies assets V.! fromEnum skyKind
          turns = fromIntegral skyWidth / (2 * pi)
          rise = fromIntegral skyHorizon * 2 / pi
      forM_ [0 .. screenH - 1] $ \y -> do
        let !vy = (fromIntegral (screenH `div` 2) - fromIntegral y - 0.5) / focalY
            !fwd = cCosP cam - vy * cSinP cam
            !upw = cSinP cam + vy * cCosP cam
            row !x
              | x >= screenW = pure ()
              | otherwise = do
                  let i = y * screenW + x
                  d <- UM.unsafeRead (fDepth fr) i
                  when (d == 0) $ do
                    let !vx = (fromIntegral x + 0.5 - fromIntegral (screenW `div` 2)) / focalX
                        !flat = sqrt (vx * vx + fwd * fwd)
                        !u = ffloor ((plYaw p + atan2 vx fwd) * turns) .&. (skyWidth - 1)
                        !v = max 0 (min (skyHorizon + 6) (skyHorizon - ffloor (atan2 upw flat * rise)))
                    SM.unsafeWrite (fColor fr) i (U.unsafeIndex (tPix sky) (v * skyWidth + u))
                  row (x + 1)
        row 0
