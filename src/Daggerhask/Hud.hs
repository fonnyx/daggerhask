-- | Everything drawn over the 3D view: weapon, gauges, compass and menus.
module Daggerhask.Hud (drawHud, drawWaiting, drawNotice) where

import Control.Monad (forM_, unless, when)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word8)

import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import Daggerhask.Atlas
import Daggerhask.Font (textWidth, wrapText)
import Daggerhask.Game
import Daggerhask.Noise (ffloor, hash)
import Daggerhask.Palette
import Daggerhask.Province (Kind (..), Town (..), bearingName, hasEnchanter, towns)
import Daggerhask.Raster
import Daggerhask.Sprites
import Daggerhask.World

gold, parchment, dimText :: Word8
gold = col Gold 13
parchment = col Bone 14
dimText = col Bone 10

-- | What there is to see until a friend is there, with the games' own messages
-- at the top.
drawWaiting :: Frame -> Game -> String -> IO ()
drawWaiting fr g foot = titleCard fr foot >> logged fr g

-- | Across the middle of the view, while a linked game stands still.
drawNotice :: Frame -> [String] -> IO ()
drawNotice fr ls = do
  let w = maximum (map textWidth ls) + 24; h = 14 + 14 * length ls
  panel fr ((screenW - w) `div` 2) 60 w h
  forM_ (zip3 [0 ..] (gold : repeat parchment) ls) $ \(i, c, l) -> drawCentered fr (70 + 14 * i) c l

logged :: Frame -> Game -> IO ()
logged fr g = forM_ (zip [0 ..] (reverse (map snd (gLog g)))) $ \(i, s) -> drawCentered fr (6 + i * 10) gold s

drawHud :: World -> Frame -> Game -> IO ()
drawHud world fr g = case gScreen g of
  Title -> titleCard fr "Press E to begin" >> messages
  Playing -> do
    forM_ (gCast g) $ \t -> when (t < castTime) $ blit fr 0 0 (castFrame (floor (t / castTime * fromIntegral castFrames)))
    weapon
    gauges
    compass fr (plYaw p) (fmap (\(x, z) -> atan2 (x - plX p) (z - plZ p)) (objective world g))
    crosshair
    messages
    forM_ (focusName world g) $ \s -> drawCentered fr 112 parchment s
  Sheet -> sheet fr g
  Inventory -> inventory fr p >> latest
  Rings -> ringCase fr p >> latest
  Automap up -> automap world fr g up
  Travel i -> travelMap world fr g i
  Talk who s svc -> do
    gauges
    let body = wrapText 236 s
        opts = maybe [] (\v -> [ show i ++ ". " ++ t | (i, (t, _)) <- zip [1 :: Int ..] (choices v g) ]) svc
        h = 30 + 10 * (length body + max 1 (length opts))
        y = 96 - h `div` 2
    panel fr 34 y 252 h
    drawTextShadow fr 42 (y + 7) gold who
    when (not (null opts)) $ let purse = if svc == Just MarkMenu then show (floor (plMagicka p) :: Int) ++ " magicka" else show (plGold p) ++ " gold" in drawTextShadow fr (278 - textWidth purse) (y + 7) dimText purse
    forM_ (zip [0 ..] body) $ \(i, l) -> drawTextShadow fr 42 (y + 19 + i * 10) parchment l
    let y' = y + 23 + 10 * length body
    if null opts then drawTextShadow fr 42 y' dimText (if who == "Signpost" then "[E] Close" else "[E] Farewell")
      else forM_ (zip [0 ..] opts) $ \(i, l) -> drawTextShadow fr 42 (y' + i * 10) gold l
  Slain -> do
    dimRect fr 0 0 screenW screenH 12
    if null (living g)
      then do
        drawCentered fr 84 (col Red 12) (if length (party g) > 1 then "You have all been slain." else "You have been slain.")
        drawCentered fr 104 dimText "[F9] Load last save     [Enter] New game"
      else do
        drawCentered fr 84 (col Red 12) "You have fallen."
        drawCentered fr 104 dimText "The others can still help you up.     [Esc] Quit"
    messages
  Leaving -> do
    dimRect fr 0 0 screenW screenH 14
    panel fr 54 70 212 60
    drawCentered fr 80 gold "Leave the game?"
    drawCentered fr 96 parchment (if length (party g) > 1 then "Your friend will go on without you." else "What you have not saved will be lost.")
    drawCentered fr 113 dimText "[Enter] Quit   [F5] Save   [Esc] Go back"
    messages
  Victory -> do
    panel fr 34 58 252 76
    drawCentered fr 68 gold "The Ashen Chalice is returned."
    forM_ (zip [0 ..] (wrapText 230 "The elder presses a heavy purse into your hands. \"Ask at the Drowned Lantern. There is always more work.\"")) $ \(i, l) ->
      drawTextShadow fr 44 (82 + i * 10) parchment l
    drawTextShadow fr 44 118 dimText "[E] Continue"
  where
    p = gPlayer g
    messages = logged fr g
    -- With time standing still in these menus, older ones would pile up.
    latest = forM_ (take 1 (gLog g)) $ \(_, s) -> drawCentered fr 5 gold s
    weapon = case gSwing g of
      Just (d, t) -> blit fr 0 0 (weaponFrame (plWeapon p) (Swung d (floor (t / swingTime (plWeapon p) * fromIntegral weaponFrames))))
      Nothing
        | raised > 0 -> do
            let kick = min 1 (gdJolt (gGuard g)) ** 1.5
                breath = maybe 0 (\t -> 1 - cos (t * 2.5)) (gdUp (gGuard g))
                sway = sin (plBob p / 2)
            blit fr (round (2 * sway + 7 * kick)) (round (breath + 2 * abs sway + 9 * kick)) (weaponFrame (plWeapon p) (Guarding (ceiling (raised * fromIntegral guardFrames) - 1)))
            when (gdJolt (gGuard g) > 1) sparks
        | otherwise -> blit fr (round (3 * sin (plBob p / 2))) (round (4 + 3 * abs (cos (plBob p / 2)))) (weaponFrame (plWeapon p) AtRest)
    -- How far up the guard is, coming up or going down again.
    raised = min 1 (case gdUp (gGuard g) of Just t -> 0.1 + t * 8; Nothing -> (gdRest (gGuard g) - guardRest) * 5 + 1) :: Float
    -- Struck from the weapon by a perfectly timed block, flying outwards.
    sparks = forM_ [0 .. 17 :: Int] $ \i -> do
      let age = 2 - gdJolt (gGuard g)
          a = 2 * pi * (fromIntegral i + hash 701 i 0) / 18
          far = (8 + 40 * age) * (0.5 + hash 702 i 0)
      forM_ [0 .. 4 :: Int] $ \k -> do
        let r = far - 1.5 * fromIntegral k
        putPx fr (164 + round (r * cos a)) (132 + round (r * sin a + 14 * age * age)) (col (if k < 2 then Bone else Gold) (15 - 2 * fromIntegral k))
    gauges = do
      gauge 8 Red (plHealth p / plMaxHealth p)
      -- What potions have still to give, on top of it.
      let mark h = max 0 (min 48 (round (48 * h / plMaxHealth p))); now = mark (plHealth p); soon = mark (plHealth p + plHealing p)
      fillRect fr 8 (screenH - 8 - soon) 6 (soon - now) (col Red 4)
      gauge 17 Leaf (plFatigue p / plMaxFatigue p)
      gauge 26 Blue (plMagicka p / plMaxMagicka p)
      -- What True Sight is holding back, and a mark while it lasts.
      when (plSight p) $ do
        fillRect fr 26 (screenH - 56) 6 (round (48 * (1 - magickaCap p / plMaxMagicka p))) (col Teal 6)
        spellMark 35 165 False (spellIcon TrueSight)
      -- The readied spell, dim when there is not enough magicka for it.
      spellMark 35 180 (plMagicka p < spellCost p (plSpell p) && not (plSpell p == TrueSight && plSight p)) (spellIcon (plSpell p))
      -- Likewise for blinking, which must also wait between uses.
      spellMark 50 180 (plMagicka p < blinkCost || gBlink g > 0) blinkIcon
      -- The enchantment on the weapon in hand, over how much of it is left.
      forM_ (charmOn p (plWeapon p)) $ \c -> do
        spellMark 65 180 (chLeft c == 0) (charmIcon (chKind c))
        fillRect fr 66 191 (ceiling (11 * fromIntegral (chLeft c) / fromIntegral (enchantCharge (chKind c)) :: Float)) 1 (charmColour (chKind c))
        when (chKind c == Riposte && chLeft c > 0 && gPoise g > 0) $ bevelIn Bone 65 180
    blinkIcon = (Violet, ["         ", "1   3    ", " 1   4   ", "  2   4  ", "   3   4 ", "  2   4  ", " 1   4   ", "1   3    ", "         "])
    spellIcon s = case s of
      Firebolt -> (Fire, ["    1    ", "   12    ", "   121   ", "  1232 1 ", " 1233211 ", " 1234321 ", " 1234321 ", "  12321  ", "   111   "])
      Frostbind -> (Sky, ["    3    ", " 2  4  2 ", "  2 4 2  ", "   242   ", "344444443", "   242   ", "  2 4 2  ", " 2  4  2 ", "    3    "])
      TrueSight -> (Teal, ["         ", "  12221  ", " 2     2 ", "2  343  2", "2  444  2", "2  343  2", " 2     2 ", "  12221  ", "         "])
      Recall -> (Gold, ["   343   ", "   3 3   ", "   343   ", "  33433  ", "    4    ", "2   4   2", "33  4  33", " 33 4 33 ", "  33433  "])
    charmIcon e = case e of
      Flame -> (Fire, ["   4     ", "   43  1 ", "  343  1 ", "  2432 2 ", " 124332  ", " 1234321 ", " 1234321 ", "  12321  ", "    4    "])
      Reaping -> (Leaf, ["  2344   ", "    344  ", "     344 ", "      34 ", "     234 ", "    2 34 ", "   2  3  ", "  2      ", " 2       "])
      Riposte -> (Gold, ["4       4", "34     43", " 34   43 ", "  34 43  ", "   343   ", "  43 34  ", " 243 342 ", "22     22", "2       2"])
    -- A bright rim, while a riposte can be made.
    bevelIn ramp x y = forM_ [0 .. 12] $ \i -> forM_ [(i, 0), (i, 12), (0, i), (12, i)] $ \(a, b) -> putPx fr (x + a) (y + b) (col ramp 15)
    spellMark x y faint (ramp, rows) = do
      bevel fr x y 13 13
      fillRect fr (x + 1) (y + 1) 11 11 1
      forM_ (zip [0 ..] rows) $ \(j, row) -> forM_ (zip [0 ..] row) $ \(i, c) ->
        when (c /= ' ') $ putPx fr (x + 2 + i) (y + 2 + j) (col ramp (5 + 2.5 * fromIntegral (fromEnum c - fromEnum '0') - (if faint then 7 else 0)))
    gauge x ramp frac = do
      let h = 48; filled = max 0 (min h (round (frac * fromIntegral h)))
      bevel fr (x - 1) (screenH - 9 - h) 8 (h + 2)
      fillRect fr x (screenH - 8 - h) 6 h 1
      forM_ [0 .. 5] $ \i -> fillRect fr (x + i) (screenH - 8 - filled) 1 filled (col ramp ([7, 10, 12, 10, 8, 6] !! i))
    crosshair = forM_ [(-3, 0), (-2, 0), (2, 0), (3, 0), (0, -2), (0, 2), (0, -3), (0, 3)] $ \(i, j) -> putPx fr (160 + i) (100 + j) (col Bone 11)

titleCard :: Frame -> String -> IO ()
titleCard fr foot = do
  dimRect fr 0 0 screenW screenH 17
  panel fr 40 34 240 134
  big 50 "DAGGERHASK"
  drawCentered fr 72 dimText "A tale of Harrowmere"
  forM_ (zip [0 ..] keysHelp) $ \(i, (k, v)) -> do
    drawTextShadow fr 66 (88 + i * 9) gold k
    drawTextShadow fr 150 (88 + i * 9) parchment v
  drawCentered fr 154 gold foot
  where
    keysHelp = [ ("W A S D, mouse", "move and look"), ("Shift, F, Space", "run, jump, blink"), ("Left click, drag", "swing, aimed swing")
               , ("Right button", "block"), ("E  Q  R  H", "use, cast, spell, potion"), ("Tab  I  M  T", "sheet, pack, map, travel"), ("F5  F9  -  =  Esc", "save, load, volume, quit") ]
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
  panel fr 50 8 220 184
  drawCentered fr 17 gold ("Wanderer, level " ++ show (charLevel p))
  forM_ (zip [0 ..] rows) $ \(i, (k, v)) -> unless (null k) $ do
    drawTextShadow fr 66 (29 + i * 9) dimText k
    drawTextShadow fr 160 (29 + i * 9) parchment v
  forM_ (zip [0 ..] (wrapText 190 (questLine g))) $ \(i, l) -> drawTextShadow fr 66 (168 + i * 10) gold l
  where
    p = gPlayer g
    of' a b = show (ceiling a :: Int) ++ " / " ++ show (round b :: Int)
    pct v = show (floor v :: Int) ++ "%"
    minutes = floor (gClock g) :: Int
    two n = (if n < 10 then "0" else "") ++ show n
    rows = [ ("Health", of' (plHealth p) (plMaxHealth p)), ("Fatigue", of' (plFatigue p) (plMaxFatigue p)), ("Magicka", of' (plMagicka p) (magickaCap p))
           , ("Slashing", pct (plSlashing p)), ("Bludgeoning", pct (plBludgeoning p)), ("Stabbing", pct (plStabbing p))
           , ("Athletics", pct (plAthletics p)), ("Destruction", pct (plDestruction p)), ("Mysticism", pct (plMysticism p))
           , ("Weapon", weaponName (plWeapon p)), ("Armour", armourName (plArmour p)), ("Spell", spellName (plSpell p))
           , ("Gold", show (plGold p)), ("Healing potions", show (plPotions p))
           , ("Time", "Day " ++ show (minutes `div` 1440 + 1) ++ ", " ++ two (minutes `div` 60 `mod` 24) ++ ":" ++ two (minutes `mod` 60)) ]

charmColour :: Enchantment -> Word8
charmColour e = case e of Flame -> col Fire 11; Reaping -> col Leaf 12; Riposte -> col Gold 13

-- | Weapons to choose from, then everything else the player has. A coloured
-- mark shows which are enchanted, dull if that is spent.
inventory :: Frame -> Player -> IO ()
inventory fr p = do
  dimRect fr 0 0 screenW screenH 14
  panel fr 36 16 248 178
  drawCentered fr 26 gold "Inventory"
  forM_ (zip [0 ..] (carried p)) $ \(i, w) -> do
    let y = 42 + i * 10
        held = w == plWeapon p
    when held $ drawTextShadow fr 48 y gold ">"
    drawTextShadow fr 58 y (if held then gold else parchment) (show (i + 1) ++ ". " ++ weaponName w)
    drawTextShadow fr 176 y (if held then gold else dimText) (weaponStats w)
    forM_ (charmOn p w) $ \c -> forM_ [(0, 3, 1), (1, 2, 3), (2, 1, 5), (3, 2, 3), (4, 3, 1)] $ \(j, o, n) ->
      fillRect fr (162 + o) (y + 1 + j) n 1 (if chLeft c > 0 then charmColour (chKind c) else col Grey 6)
  forM_ (zip [0 ..] [("Enchantment", maybe "None" charge (charmOn p (plWeapon p))), ("Armour", armourName (plArmour p)), ("Rings", if null (plWorn p) then "None" else worn), ("Healing potions", show (plPotions p)), ("Gold", show (plGold p))]) $ \(i, (k, v)) -> do
    drawTextShadow fr 58 (134 + i * 9) dimText k
    drawTextShadow fr (if k == "Rings" then 276 - max 100 (textWidth v) else 176) (134 + i * 9) parchment v
  drawCentered fr 181 dimText ((if length (carried p) > 1 then "[1-" ++ show (length (carried p)) ++ "] Ready a weapon   " else "") ++ "[R] Rings   [I] Close")
  where
    charge c = enchantName (chKind c) ++ ", " ++ show (chLeft c) ++ " of " ++ show (enchantCharge (chKind c))
    worn = concat (zipWith (++) ("" : repeat ", ") (map ringName (plWorn p)))

-- | Rings to put on and take off, with what each does.
ringCase :: Frame -> Player -> IO ()
ringCase fr p = do
  dimRect fr 0 0 screenW screenH 14
  panel fr 36 16 248 178
  drawCentered fr 26 gold "Rings"
  when (null (plRings p)) $ drawCentered fr 90 dimText "You have none. Enchanters sell them."
  forM_ (zip [0 ..] (plRings p)) $ \(i, r) -> do
    let y = 46 + i * 26
        on = r `elem` plWorn p
    when on $ drawTextShadow fr 48 y gold ">"
    drawTextShadow fr 58 y (if on then gold else parchment) (show (i + 1 :: Int) ++ ". " ++ ringName r)
    when on $ drawTextShadow fr 176 y gold "On your hand"
    drawTextShadow fr 72 (y + 10) dimText (if r == LastBreath && plDim p then "Dark, until a chapel relights it" else capital (ringLine r))
  drawCentered fr 181 dimText ((if null (plRings p) then "" else "[1-" ++ show (length (plRings p)) ++ "] Put on or take off   ") ++ "[R] Weapons   [I] Close")

-- | The province, with the chosen destination described beside it.
travelMap :: World -> Frame -> Game -> Int -> IO ()
travelMap world fr g sel = do
  fillRect fr 0 0 screenW screenH (col Brown 1)
  bevel fr (x0 - 2) (y0 - 2) (atlasW + 4) (atlasH + 4)
  forM_ [0 .. atlasH - 1] $ \j -> forM_ [0 .. atlasW - 1] $ \i -> putPx fr (x0 + i) (y0 + j) (atlas U.! (j * atlasW + i))
  forM_ towns $ \t -> do
    let (x, y) = at (tnX t) (tnZ t)
        r = case tnKind t of City -> 2; Market -> 1; Village -> 1; Hamlet -> 0
    fillRect fr (x - r - 1) (y - r - 1) (2 * r + 3) (2 * r + 3) 1
    fillRect fr (x - r) (y - r) (2 * r + 1) (2 * r + 1) (if tnKind t >= Market then col Gold 14 else parchment)
  forM_ (objective world g) $ \(x, z) -> let (i, j) = at x z in fillRect fr (i - 1) (j - 1) 3 3 1 >> putPx fr i j (col Fire 14) >> forM_ [(1, 0), (-1, 0), (0, 1), (0, -1)] (\(a, b) -> putPx fr (i + a) (j + b) (col Fire 11))
  forM_ [ t | t <- towns, tnKind t == City || tnId t == 0, tnId t /= sel ] $ \t -> label parchment (tnName t) (tnX t) (tnZ t)
  let (px, py) = at (plX p) (plZ p)
  forM_ [-3 .. 3] $ \k -> putPx fr (px + k) py (col Red 13) >> putPx fr px (py + k) (col Red 13)
  forM_ (take 1 (drop sel (destinations g))) $ \q -> do
    let (x, y) = at (dsX q) (dsZ q)
        (far, minutes) = journey g q
        km = round (far / 100) :: Int
        hours = round (minutes / 60) :: Int
        there = gClock g + realToFrac minutes
        time = floor there :: Int
        two n = (if n < 10 then "0" else "") ++ show n
    forM_ [(-1, -1), (1, -1), (-1, 1), (1, 1)] $ \(a, b) -> forM_ [0 .. 2] $ \k -> do
      putPx fr (x + a * (5 - k)) (y + b * 5) (col Gold 15)
      putPx fr (x + a * 5) (y + b * (5 - k)) (col Gold 15)
    label gold (dsName q) (dsX q) (dsZ q)
    let name = wrapText 96 (dsName q)
        y1 = 24 + 10 * length name
        row n c s = drawTextShadow fr side (y1 + 10 * n) c s
    forM_ (zip [0 ..] name) $ \(n, l) -> drawTextShadow fr side (22 + 10 * n) gold l
    row 0 dimText (dsKind q)
    when (any hasEnchanter (take 1 (drop sel towns))) $ row 1 (col Violet 13) "Enchanter"
    if far < 120 then row 2 parchment "You are here." else do
      row 2 parchment (show (km `div` 10) ++ "." ++ show (km `mod` 10) ++ " km")
      row 3 parchment (bearingName (dsX q - plX p) (dsZ q - plZ p))
      row 5 parchment (if hours < 1 then "A short walk" else "About " ++ show hours ++ (if hours == 1 then " hour" else " hours"))
      row 6 parchment ("Arrive at " ++ two (time `div` 60 `mod` 24) ++ ":" ++ two (time `mod` 60))
      if null (afterDark g q) then pure () else row 8 (col Red 13) "Partly after dark"
  drawTextShadow fr side 8 dimText "Travel"
  forM_ (zip [0 ..] ["[W A S D] Choose", "[E] Set out", "[T] Close"]) $ \(n, s) -> drawTextShadow fr side (158 + 10 * n) dimText s
  where
    p = gPlayer g
    (x0, y0) = (8, 15)
    side = x0 + atlasW + 8
    at x z = let (i, j) = onAtlas x z in (x0 + i, y0 + j)
    -- Beside its place, but kept on the map.
    label c s x z =
      let (i, j) = at x z; w = textWidth s
          x' = if i + 8 + w > x0 + atlasW then i - 7 - w else i + 8; y' = max (y0 + 1) (min (y0 + atlasH - 9) (j - 3))
      in dimRect fr (x' - 1) (y' - 1) (w + 1) 9 9 >> drawTextShadow fr x' y' c s

-- | Of the place around the player, or of another storey over or under it.
automap :: World -> Frame -> Game -> Int -> IO ()
automap world fr g up = do
  dimRect fr 0 0 screenW screenH 6
  drawCentered fr 5 gold (placeName g ++ (if lvStoreys lv > 1 then ", level " ++ show (lvStoreys lv - storey) ++ " of " ++ show (lvStoreys lv) else ""))
  forM_ [-(halfH `div` px) .. halfH `div` px] $ \j -> forM_ [-(150 `div` px) .. 150 `div` px] $ \i -> do
    let c = lvMapCell lv storey (cx + i) (cz + j)
    when (c /= 0 && charted lv g (cx + i, cz + j, storey)) $
      fillRect fr (160 + i * px) (103 - j * px) (px - edge) (px - edge) c
  unless indoors $ drawCentered fr 191 dimText "[T] Travel map"
  when (lvStoreys lv > 1) $ drawCentered fr 191 dimText "[W S] Up or down a level"
  when (gArea g == Crypt) $ forM_ (zip [0 ..] (foldr (:) [] (lvDoors lv))) $ \(i, d) -> do
    let di = ffloor (dX d / lvCell lv); dj = ffloor (dZ d / lvCell lv)
    when (S.member (di, dj, storey) (gSeen g) && on (dX d, dY d, dZ d) && known g i d && not (dry i d)) $
      fillRect fr (161 + (di - cx) * px) (104 - (dj - cz) * px) (px - 2) (px - 2) (if doorOpenness g i > 0.5 then col Brown 9 else case dMake d of Portcullis -> col Sky 9; Flood _ -> col Blue 11; _ -> col Red 8)
  when (gArea g == Crypt) $ forM_ (lvLevers lv) $ \l -> do
    let li = ffloor (leX l / lvCell lv); lj = ffloor (leZ l / lvCell lv)
    when (S.member (li, lj, storey) (gSeen g) && on (leX l, leY l, leZ l)) $
      fillRect fr (161 + (li - cx) * px) (104 - (lj - cz) * px) (px - 2) (px - 2) (if doorOpenness g (leDoor l) > 0.5 then col Brown 5 else col Sky 14)
  when (gArea g == Crypt) $ forM_ (zip [0 ..] (V.toList (lvTraps lv))) $ \(i, t) -> do
    let ti = ffloor (tpX t / lvCell lv); tj = ffloor (tpZ t / lvCell lv)
    when (trapKnown g i && S.member (ti, tj, storey) (gSeen g) && on (tpX t, tpY t, tpZ t)) $
      fillRect fr (161 + (ti - cx) * px) (104 - (tj - cz) * px) (px - 2) (px - 2) (col Fire 9)
  when (up == 0) $ forM_ (objective world g) $ \(x, z) -> mark x z (col Fire 11)
  -- Creatures that True Sight shows, wherever they are on this storey.
  forM_ [ (hostile (mbLook m), i, j) | m <- M.findWithDefault [] (gArea g) (gMobs g), revealed g m, on (mbX m, mbY m, mbZ m)
        , let i = 160 + ffloor ((mbX m / lvCell lv - fromIntegral cx) * fromIntegral px), let j = 103 + px - ffloor ((mbZ m / lvCell lv - fromIntegral cz) * fromIntegral px)
        , abs (i - 160) < 150, abs (j - 103) < halfH ] $ \(foe, i, j) -> do
    fillRect fr (i - 2) (j - 2) 5 5 1
    fillRect fr (i - 1) (j - 1) 3 3 (if foe then col Violet 14 else col Teal 14)
  forM_ [0 .. 6] $ \k -> do
    let t = fromIntegral (k :: Int)
    putPx fr (162 + round (sin (plYaw p) * t)) (105 - round (cos (plYaw p) * t)) (col Fire (if up == 0 then 14 else 7))
  fillRect fr 161 104 3 3 (col Grey (if up == 0 then 15 else 8))
  where
    -- Nothing is left to see once a dip is drained.
    dry i d = case dMake d of Flood _ -> doorOpenness g i > 0.5; _ -> False
    p = gPlayer g
    lv = level world (gArea g)
    storey = lvStorey lv (plX p, plY p, plZ p) + up
    on q = lvStorey lv q == storey
    indoors = gArea g /= Wilds
    px = if indoors then 6 else 3
    edge = if gArea g == Crypt then 1 else 0
    halfH = 84
    cx = ffloor (plX p / lvCell lv); cz = ffloor (plZ p / lvCell lv)
    -- Kept on the map's edge when the place itself is off it.
    mark x z c = fillRect fr (159 + within 148 ((ffloor (x / lvCell lv) - cx) * px)) (102 - within 82 ((ffloor (z / lvCell lv) - cz) * px)) (px + 2) (px + 2) c
    within m = max (-m) . min m
