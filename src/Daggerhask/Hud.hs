-- | Everything drawn over the 3D view: weapon, gauges, compass and menus.
module Daggerhask.Hud (drawHud) where

import Control.Monad (forM_, unless, when)
import qualified Data.Set as S
import Data.Word (Word8)

import Daggerhask.Font (textWidth, wrapText)
import Daggerhask.Game
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Palette
import Daggerhask.Raster
import Daggerhask.Sprites
import Daggerhask.World

gold, parchment, dimText :: Word8
gold = col Gold 13
parchment = col Bone 14
dimText = col Bone 10

drawHud :: World -> Frame -> Game -> IO ()
drawHud world fr g = case gScreen g of
  Title -> titleCard fr
  Playing -> do
    forM_ (gCast g) $ \t -> blit fr 0 0 (castFrame (floor (t / castTime * fromIntegral castFrames)))
    weapon
    gauges
    compass fr (plYaw p) (fmap (\(x, z) -> atan2 (x - plX p) (z - plZ p)) (objective world g))
    crosshair
    forM_ (zip [0 ..] (reverse (map snd (gLog g)))) $ \(i, s) -> drawCentered fr (6 + i * 10) gold s
    forM_ (focusName world g) $ \s -> drawCentered fr 112 parchment s
  Sheet -> sheet fr g
  Inventory -> inventory fr p
  Automap -> automap world fr g
  Talk who s svc -> do
    gauges
    let body = wrapText 236 s
        opts = maybe [] (\v -> [ show i ++ ". " ++ t | (i, (t, _)) <- zip [1 :: Int ..] (choices v g) ]) svc
        h = 30 + 10 * (length body + max 1 (length opts))
        y = 96 - h `div` 2
    panel fr 34 y 252 h
    drawTextShadow fr 42 (y + 7) gold who
    when (not (null opts)) $ let purse = show (plGold p) ++ " gold" in drawTextShadow fr (278 - textWidth purse) (y + 7) dimText purse
    forM_ (zip [0 ..] body) $ \(i, l) -> drawTextShadow fr 42 (y + 19 + i * 10) parchment l
    let y' = y + 23 + 10 * length body
    if null opts then drawTextShadow fr 42 y' dimText "[E] Farewell"
      else forM_ (zip [0 ..] opts) $ \(i, l) -> drawTextShadow fr 42 (y' + i * 10) gold l
  Slain -> do
    dimRect fr 0 0 screenW screenH 12
    drawCentered fr 84 (col Red 12) "You have been slain."
    drawCentered fr 104 dimText "[F9] Load last save     [Enter] New game"
  Victory -> do
    panel fr 34 58 252 76
    drawCentered fr 68 gold "The Ashen Chalice is returned."
    forM_ (zip [0 ..] (wrapText 230 "The elder presses a heavy purse into your hands. \"Ask at the Drowned Lantern. There is always more work.\"")) $ \(i, l) ->
      drawTextShadow fr 44 (82 + i * 10) parchment l
    drawTextShadow fr 44 118 dimText "[E] Continue"
  where
    p = gPlayer g
    weapon = case gSwing g of
      Nothing -> blit fr (round (3 * sin (plBob p / 2))) (round (4 + 3 * abs (cos (plBob p / 2)))) (weaponFrame (plWeapon p) Nothing)
      Just (d, t) -> blit fr 0 0 (weaponFrame (plWeapon p) (Just (d, floor (t / swingTime (plWeapon p) * fromIntegral weaponFrames))))
    gauges = do
      gauge 8 Red (plHealth p / plMaxHealth p)
      gauge 17 Leaf (plFatigue p / plMaxFatigue p)
      gauge 26 Blue (plMagicka p / plMaxMagicka p)
    gauge x ramp frac = do
      let h = 48; filled = max 0 (min h (round (frac * fromIntegral h)))
      bevel fr (x - 1) (screenH - 9 - h) 8 (h + 2)
      fillRect fr x (screenH - 8 - h) 6 h 1
      forM_ [0 .. 5] $ \i -> fillRect fr (x + i) (screenH - 8 - filled) 1 filled (col ramp ([7, 10, 12, 10, 8, 6] !! i))
    crosshair = forM_ [(-3, 0), (-2, 0), (2, 0), (3, 0), (0, -2), (0, 2), (0, -3), (0, 3)] $ \(i, j) -> putPx fr (160 + i) (100 + j) (col Bone 11)

titleCard :: Frame -> IO ()
titleCard fr = do
  dimRect fr 0 0 screenW screenH 17
  panel fr 40 34 240 134
  big 50 "DAGGERHASK"
  drawCentered fr 72 dimText "A tale of Harrowmere"
  forM_ (zip [0 ..] keysHelp) $ \(i, (k, v)) -> do
    drawTextShadow fr 66 (88 + i * 9) gold k
    drawTextShadow fr 150 (88 + i * 9) parchment v
  drawCentered fr 154 gold "Press E to begin"
  where
    keysHelp = [ ("W A S D, mouse", "move and look"), ("Shift, Space", "run, jump"), ("Left button", "swing weapon")
               , ("Right drag", "directed swing"), ("E   Q   H", "use, firebolt, potion"), ("Tab  I  M  Esc", "sheet, pack, map, quit"), ("F5   F9   -   =", "save, load, volume") ]
    -- Double-size lettering drawn by stretching a scratch frame.
    big y s = do
      tmp <- newFrame
      drawText tmp 0 0 2 s
      let w = 2 * length s * 6
          x0 = (screenW - w) `div` 2 + 2
      forM_ [0 .. 15] $ \j -> forM_ [0 .. w] $ \i -> do
        lit <- pixelAt tmp (i `div` 2) (j `div` 2)
        when lit $ putPx fr (x0 + i + 1) (y + j + 1) 1
      forM_ [0 .. 15] $ \j -> forM_ [0 .. w] $ \i -> do
        lit <- pixelAt tmp (i `div` 2) (j `div` 2)
        when lit $ putPx fr (x0 + i) (y + j) (col Gold (15 - fromIntegral j * 0.45))

pixelAt :: Frame -> Int -> Int -> IO Bool
pixelAt fr x y = (== 2) <$> readPx fr x y

-- | Compass strip, with a flame-coloured pip towards the current objective.
compass :: Frame -> Float -> Maybe Float -> IO ()
compass fr yaw goal = do
  let x0 = 248; y0 = 184; w = 64; h = 10
  bevel fr (x0 - 1) (y0 - 1) (w + 2) (h + 2)
  fillRect fr x0 y0 w h (col Brown 2)
  forM_ [0 .. 31 :: Int] $ \k -> do
    let off = wrapped (fromIntegral k * pi / 16 - yaw)
        x = x0 + w `div` 2 + round (off * 26)
    when (x > x0 + 3 && x < x0 + w - 5) $
      if k `mod` 8 == 0 then drawText fr (x - 2) (y0 + 1) (if k == 0 then col Red 12 else gold) [("NESW" !! (k `div` 8))]
        else fillRect fr x (y0 + if even k then 3 else 5) 1 (if even k then 5 else 3) (col Tan 9)
  fillRect fr (x0 + w `div` 2) (y0 - 3) 1 3 gold
  forM_ goal $ \a -> do
    let x = x0 + w `div` 2 + max (-29) (min 29 (round (wrapped (a - yaw) * 26)))
    fillRect fr (x - 1) (y0 + 7) 3 2 (col Fire 10)
    putPx fr x (y0 + 6) (col Fire 13)
  where wrapped a = a - 2 * pi * fromIntegral (ffloor ((a + pi) / (2 * pi))) :: Float

-- | A stone slab with a bevelled rim.
panel :: Frame -> Int -> Int -> Int -> Int -> IO ()
panel fr x y w h = do
  forM_ [0 .. h - 1] $ \j -> forM_ [0 .. w - 1] $ \i ->
    putPx fr (x + i) (y + j) (col Brown (2 + 1.6 * hash 301 ((x + i) `div` 3) (y + j)))
  bevel fr x y w h
  bevel fr (x + 2) (y + 2) (w - 4) (h - 4)

bevel :: Frame -> Int -> Int -> Int -> Int -> IO ()
bevel fr x y w h = do
  fillRect fr x y w 1 (col Gold 9)
  fillRect fr x y 1 h (col Gold 9)
  fillRect fr x (y + h - 1) w 1 (col Gold 3)
  fillRect fr (x + w - 1) y 1 h (col Gold 3)

sheet :: Frame -> Game -> IO ()
sheet fr g = do
  dimRect fr 0 0 screenW screenH 14
  panel fr 50 22 220 156
  drawCentered fr 32 gold ("Wanderer, level " ++ show (charLevel p))
  forM_ (zip [0 ..] rows) $ \(i, (k, v)) -> unless (null k) $ do
    drawTextShadow fr 66 (46 + i * 9) dimText k
    drawTextShadow fr 160 (46 + i * 9) parchment v
  forM_ (zip [0 ..] (wrapText 190 (questLine g))) $ \(i, l) -> drawTextShadow fr 66 (152 + i * 10) gold l
  where
    p = gPlayer g
    of' a b = show (ceiling a :: Int) ++ " / " ++ show (round b :: Int)
    pct v = show (floor v :: Int) ++ "%"
    minutes = floor (gClock g) :: Int
    two n = (if n < 10 then "0" else "") ++ show n
    rows = [ ("Health", of' (plHealth p) (plMaxHealth p)), ("Fatigue", of' (plFatigue p) (plMaxFatigue p)), ("Magicka", of' (plMagicka p) (plMaxMagicka p))
           , ("Weapon skill", pct (plBlade p)), ("Athletics", pct (plAthletics p)), ("Destruction", pct (plDestruction p))
           , ("Weapon", weaponName (plWeapon p)), ("Armour", armourName (plArmour p))
           , ("Gold", show (plGold p)), ("Healing potions", show (plPotions p))
           , ("Time", "Day " ++ show (minutes `div` 1440 + 1) ++ ", " ++ two (minutes `div` 60 `mod` 24) ++ ":" ++ two (minutes `mod` 60)) ]

-- | Weapons to choose from, then everything else the player has.
inventory :: Frame -> Player -> IO ()
inventory fr p = do
  dimRect fr 0 0 screenW screenH 14
  panel fr 36 16 248 168
  drawCentered fr 26 gold "Inventory"
  forM_ (zip [0 ..] (carried p)) $ \(i, w) -> do
    let y = 42 + i * 10
        held = w == plWeapon p
    when held $ drawTextShadow fr 48 y gold ">"
    drawTextShadow fr 58 y (if held then gold else parchment) (show (i + 1) ++ ". " ++ weaponName w)
    drawTextShadow fr 176 y (if held then gold else dimText) (weaponStats w)
  forM_ (zip [0 ..] [("Armour", armourName (plArmour p)), ("Healing potions", show (plPotions p)), ("Gold", show (plGold p))]) $ \(i, (k, v)) -> do
    drawTextShadow fr 58 (138 + i * 9) dimText k
    drawTextShadow fr 176 (138 + i * 9) parchment v
  drawCentered fr 169 dimText (if length (carried p) > 1 then "[1-" ++ show (length (carried p)) ++ "] Ready a weapon     [I] Close" else "[I] Close")

automap :: World -> Frame -> Game -> IO ()
automap world fr g = do
  dimRect fr 0 0 screenW screenH 6
  drawCentered fr 5 gold (if indoors then cryptName g else whereabouts g)
  forM_ [-(halfH `div` px) .. halfH `div` px] $ \j -> forM_ [-(150 `div` px) .. 150 `div` px] $ \i -> do
    let c = lvMapCell lv (cx + i) (cz + j)
    when (c /= 0 && (not indoors || S.member (cx + i, cz + j) (gSeen g))) $
      fillRect fr (160 + i * px) (103 - j * px) (px - edge) (px - edge) c
  when indoors $ forM_ (zip [0 ..] (foldr (:) [] (lvDoors lv))) $ \(i, d) -> do
    let di = ffloor (dX d / lvCell lv); dj = ffloor (dZ d / lvCell lv)
    when (S.member (di, dj) (gSeen g)) $
      fillRect fr (161 + (di - cx) * px) (104 - (dj - cz) * px) (px - 2) (px - 2) (if doorOpenness g i > 0.5 then col Brown 9 else col Red 8)
  forM_ (objective world g) $ \(x, z) -> mark x z (col Fire 11)
  forM_ [0 .. 6] $ \k -> do
    let t = fromIntegral (k :: Int)
    putPx fr (162 + round (sin (plYaw p) * t)) (105 - round (cos (plYaw p) * t)) (col Fire 14)
  fillRect fr 161 104 3 3 (col Grey 15)
  where
    p = gPlayer g
    lv = level world (gArea g)
    indoors = gArea g == Crypt
    px = if indoors then 6 else 3
    edge = if indoors then 1 else 0
    halfH = 84
    cx = ffloor (plX p / lvCell lv); cz = ffloor (plZ p / lvCell lv)
    -- Kept on the map's edge when the place itself is off it.
    mark x z c = fillRect fr (159 + within 148 ((ffloor (x / lvCell lv) - cx) * px)) (102 - within 82 ((ffloor (z / lvCell lv) - cz) * px)) (px + 2) (px + 2) c
    within m = max (-m) . min m
