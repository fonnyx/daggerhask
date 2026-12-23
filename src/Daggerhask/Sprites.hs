-- | Billboard sprites, modelled from lit capsules and ellipses so that they
-- have the pre-rendered look of mid-90s sprite art. The skeleton warrior really
-- is rendered beforehand; see "Daggerhask.Sheet".
module Daggerhask.Sprites
  ( Sprite (..), Look (..), monsters, MobFrame (..), sprite, allSprites, warriorSizes, Motion (..), motionFrames, warriorSpan, SwingDir (..), Weapon (..), WeaponKind (..), Material (..), weaponMake, Pose (..), weaponFrame, weaponFrames, guardFrames, castFrame, castFrames
  ) where

import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

import Daggerhask.Noise
import Daggerhask.Palette
import Daggerhask.Sheet
import Daggerhask.Texture

data Look = LRat | LSkeleton | LGhoul | LLich | LWolf | LWraith | LMimic | LCaller | LIronbound | LElder | LVillager !Int
  | LInnkeeper | LMerchant | LAcolyte
  | LPatron !Int  -- ^ sitting on a stool with a drink, which is raised in 'FWindup'
  deriving (Eq, Ord, Show, Read)

-- | Everything that attacks the player.
monsters :: [Look]
monsters = [LRat, LSkeleton, LGhoul, LLich, LWolf, LWraith, LMimic, LCaller, LIronbound]

data MobFrame = FIdle | FWalkA | FWalkB | FWindup | FStrike | FCorpse
  deriving (Eq, Ord, Show, Enum, Bounded)

data Sprite
  = SOak | SPine | SBirch | SBush | SBoulder | SBarrel
  | SReeds | SDeadTree | SHeather | SSign | SLever !Bool  -- ^ whether it is down
  | SBones | SRoots | SUrn | SCrystal  -- ^ what lies about in crypts of some themes; roots hang
  | SFace !Bool  -- ^ a stone face that spits fire, and whether it just has
  | STorch !Int | SFire !Int | SFrost !Int | SGold | SPotion | SRelic
  | SLure !Int  -- ^ a mimic posing as gold; its eyes are open in frame 1, and True Sight shows frame 2
  | SStool | STankard | SCandle !Int | SCandles !Int | SLamp !Int | SHearth !Int | SMail  -- ^ furnishings
  | SMob !Look !MobFrame
  | SCharged !MobFrame  -- ^ an ironbound with a spell in its runes
  | SAgape !MobFrame    -- ^ an ironbound with its visor open
  | SWarrior !Motion !Int !Int  -- ^ a frame of one of the skeleton's motions, halved in size so many times
  | SIce !Sprite  -- ^ a creature frozen stiff
  deriving (Eq, Ord, Show)

-- | Every sprite the game can show, for building a cache up front.
allSprites :: [Sprite]
allSprites =
  [SOak, SPine, SBirch, SBush, SBoulder, SBarrel, SReeds, SDeadTree, SHeather, SSign, SGold, SPotion, SRelic, SStool, STankard, SMail, SBones, SRoots, SUrn, SCrystal]
  ++ [ f i | f <- [STorch, SFire, SFrost, SLure, SCandle, SCandles, SLamp, SHearth], i <- [0, 1] ]
  ++ [SLure 2, SLever False, SLever True, SFace False, SFace True]
  ++ [ SMob l f | l <- painted ++ [LElder] ++ map LVillager [0 .. 5], f <- [minBound .. maxBound] ]
  ++ [ SMob l FIdle | l <- [LInnkeeper, LMerchant, LAcolyte] ] ++ [ SMob (LPatron n) f | n <- [0 .. 5], f <- [FIdle, FWindup] ]
  ++ [ SCharged f | f <- [FIdle .. FStrike] ] ++ [SAgape FIdle]
  ++ [ SIce (SMob l f) | l <- painted, f <- [FIdle, FWalkA, FWalkB] ]
  ++ [ s | k <- [0 .. warriorSizes - 1], m <- [minBound .. maxBound], i <- [0 .. motionFrames m - 1], s <- SWarrior m i k : [ SIce (SWarrior m i k) | m == Walk ] ]
  where painted = filter (/= LSkeleton) monsters

-- | How many sizes the skeleton comes in.
warriorSizes :: Int
warriorSizes = 3

-- | By motion, frame and size. Kept, as each size is made from the last.
warriorImages :: V.Vector (V.Vector (V.Vector Texture))
warriorImages = V.fromList [ V.fromList [ V.iterateN warriorSizes halved (warriorFrame m i) | i <- [0 .. motionFrames m - 1] ] | m <- [minBound .. maxBound] ]

-- Painted back to front; coordinates are texels, y down.
data Prim
  = Cap !Ramp !Float !Float !Float !Float !Float !Float !Float  -- ^ ramp, base shade, x1 y1 r1 x2 y2 r2
  | Ell !Ramp !Float !Float !Float !Float !Float                -- ^ ramp, base shade, cx cy rx ry
  | Foliage !Ramp !Float !Float !Float !Float !Float            -- ^ ragged ellipse
  | Bar !Ramp !Float !Float !Float !Float !Float !Float !Float  -- ^ flat two-tone blade, as Cap
  | Glow !Ramp !Float !Float !Float !Float !Float               -- ^ unlit ellipse, bright in the middle

-- | A primitive moved down the image.
lowered :: Float -> Prim -> Prim
lowered d p = case p of
  Cap r b x1 y1 r1 x2 y2 r2 -> Cap r b x1 (y1 + d) r1 x2 (y2 + d) r2
  Bar r b x1 y1 r1 x2 y2 r2 -> Bar r b x1 (y1 + d) r1 x2 (y2 + d) r2
  Ell r b cx cy rx ry -> Ell r b cx (cy + d) rx ry
  Foliage r b cx cy rx ry -> Foliage r b cx (cy + d) rx ry
  Glow r b cx cy rx ry -> Glow r b cx (cy + d) rx ry

-- | Colour of a primitive at a texel, or 0 if it does not cover it.
shadeAt :: Int -> Int -> Prim -> Word8
shadeAt ix iy prim = case prim of
  Cap r b x1 y1 r1 x2 y2 r2 ->
    let (t, _) = project x1 y1 x2 y2
        rad = r1 + (r2 - r1) * t
        nx = (x - (x1 + (x2 - x1) * t)) / rad
        ny = (y - (y1 + (y2 - y1) * t)) / rad
    in lit r b nx ny
  Ell r b cx cy rx ry -> lit r b ((x - cx) / rx) ((y - cy) / ry)
  Foliage r b cx cy rx ry ->
    let nx = (x - cx) / rx; ny = (y - cy) / ry
        rag = noise 5 1024 (x / 2.2) (y / 2.2)
        d = nx * nx + ny * ny
    in if d + rag * 0.75 > 1.12 then 0
       else col r (b - nx * 1.8 - ny * 2.6 + 7 * (rag - 0.5) + 3 * (hash 6 ix iy - 0.5))
  Bar r b x1 y1 r1 x2 y2 r2 ->
    let (t, side) = project x1 y1 x2 y2
        rad = r1 + (r2 - r1) * t
    in if t <= 0 || t >= 1 || abs side > rad then 0
       else col r (b + (if side < 0 then 2.6 else -2) - (if abs side > rad - 0.8 then 1.6 else 0) + hash 8 ix iy)
  Glow r b cx cy rx ry ->
    let nx = (x - cx) / rx; ny = (y - cy) / ry; d = nx * nx + ny * ny
    in if d > 1 then 0 else col r (b + 5 * (1 - d))
  where
    x = fromIntegral ix + 0.5; y = fromIntegral iy + 0.5
    lit r b nx ny
      | d >= 1 = 0
      | otherwise = col r (b + 5 * (-0.45 * nx - 0.6 * ny + 0.66 * sqrt (1 - d)) - 2 + 1.4 * (hash 7 ix iy - 0.5))
      where d = nx * nx + ny * ny
    -- Position along the segment (0..1) and signed distance from its line.
    project x1 y1 x2 y2 =
      let dx = x2 - x1; dy = y2 - y1; len2 = max 1e-4 (dx * dx + dy * dy)
          t = max 0 (min 1 (((x - x1) * dx + (y - y1) * dy) / len2))
      in (t, ((x - x1) * dy - (y - y1) * dx) / sqrt len2)

-- | A texel seen through ice: blue-white by brightness, with streaks of frost.
iced :: Int -> Int -> Word8 -> Word8
iced w i c
  | c == 0 = 0
  | otherwise = col Sky (3 + 14 * bright + (if noise 9 1024 (fromIntegral (x + y) / 2) (fromIntegral (x - y) / 9) > 0.68 then 3 else 0))
  where
    (y, x) = i `quotRem` w
    (r, g, b) = paletteRGB U.! fromIntegral c
    bright = fromIntegral (3 * r + 6 * g + b) / 2550

render :: Int -> Int -> [Prim] -> Texture
render w h prims = mkTexture w h (\x y -> firstHit [ shadeAt x y p | p <- topFirst ])
  where
    topFirst = reverse prims
    firstHit cs = case dropWhile (== 0) cs of
      (c : _) -> c
      [] -> 0

-- | The image for a sprite. All sides are powers of two.
sprite :: Sprite -> Texture
sprite s = case s of
  SOak -> render 64 128 (trunk Brown ++ leaves Leaf 5.6 1 [(32, 40, 28, 26), (18, 56, 17, 16), (46, 54, 17, 17), (32, 24, 19, 18), (30, 62, 20, 14)])
  SBirch -> render 64 128 (trunk Bone ++ leaves Olive 7 2 [(32, 36, 20, 28), (22, 56, 14, 18), (42, 52, 14, 20), (32, 18, 13, 14)])
  SPine -> render 64 128 (trunk Brown ++ concat
    [ leaves Moss 4 (3 + i) [(32, 96 - fromIntegral i * 12, 25 - fromIntegral i * 3, 12)] | i <- [0 .. 7] ])
  SBush -> render 64 64 (leaves Leaf 5 9 [(20, 48, 17, 15), (44, 48, 17, 15), (32, 40, 18, 16), (32, 54, 26, 10)])
  SBoulder -> render 64 64 [Ell Stone 6 30 50 26 17, Ell Stone 7 42 53 18 12, Ell Moss 6 22 41 10 5]
  SBarrel -> render 64 64
    [ Cap Brown 6 32 24 17 32 50 17, Ell Brown 3 32 16 15 6
    , Bar Grey 6 14 28 2 50 28 2, Bar Grey 6 14 48 2 50 48 2 ]
  SReeds -> render 32 32 [ Bar (if even i then Olive else Moss) (6 + 4 * hash 35 i 0) x 32 1.1 (x + 9 * (hash 36 i 0 - 0.5)) (4 + 14 * hash 37 i 0) 0.6 | i <- [0 .. 22 :: Int], let x = 3 + 26 * hash 38 i 0 ]
  SDeadTree -> render 64 128 (Cap Grey 4 30 122 5 33 58 3 : [ Cap Grey 4.5 a b r c d 0.8 | (a, b, r, c, d) <- [(33, 62, 3, 36, 14), (31, 86, 2.4, 10, 56), (17, 65, 1.4, 16, 40), (32, 74, 2.4, 54, 46), (45, 57, 1.4, 44, 34), (35, 38, 1.6, 22, 20), (35, 32, 1.4, 48, 14)] ])
  SHeather -> render 32 32 (leaves Violet 6 12 [(10, 25, 9, 6), (22, 25, 9, 6), (16, 22, 9, 6)])
  SSign -> render 64 64 [Cap Brown 5 32 62 2.6 32 8 2.2, Bar Tan 8 8 18 5 50 18 5, Bar Brown 3 14 18 0.8 44 18 0.8, Bar Tan 7 16 32 5 58 32 5, Bar Brown 3 22 32 0.8 52 32 0.8]
  SBones -> render 64 32
    ([ Cap Bone (5 + 2 * hash 151 i 0) x y 1.3 (x + 13 * cos a) (y - 5 * abs (sin a)) 1.5 | i <- [0 .. 11 :: Int], let x = 8 + 40 * hash 152 i 0, let y = 30 - 9 * hash 153 i 0, let a = pi * hash 154 i 0 ]
     ++ concat [ [Ell Bone 7 x y 6 5.4, Ell Bone 6 x (y + 4.4) 3.4 2.4, Ell Brown 0 (x - 2.4) (y + 0.6) 1.5 1.7, Ell Brown 0 (x + 2.2) (y + 0.6) 1.5 1.7] | (x, y) <- [(20, 22), (43, 24), (32, 14)] ])
  SRoots -> render 64 64 (concat
    [ [Cap Brown b x 0 (2.4 * k) (x + 7 * u) 24 (1.7 * k), Cap Brown b (x + 7 * u) 24 (1.7 * k) (x + 7 * u - 6 * v) (30 + 30 * k) 0.5]
    | i <- [0 .. 9 :: Int], let x = 10 + 44 * hash 155 i 0, let u = hash 156 i 0 - 0.5, let v = hash 157 i 0 - 0.5, let k = 0.45 + 0.55 * hash 158 i 0, let b = 4 + 3 * hash 159 i 0 ])
  SUrn -> render 32 32 [Ell Tan 6 16 19 10 10, Cap Tan 5 12 29 2 20 29 2, Cap Tan 7 14 8 3 18 8 3, Bar Tan 9 9 5 1.6 23 5 1.6, Bar Red 5 7 17 1.4 25 17 1.4, Bar Red 5 8 22 1 24 22 1]
  SCrystal -> render 32 32 [ Bar Sky (8 + 3 * hash 160 i 0) x 32 w (x + lean) y 0.4 | (i, x, y, w, lean) <- [(0 :: Int, 8, 14, 3, -5), (1, 25, 12, 3, 5), (2, 12, 6, 3.6, -2), (3, 20, 3, 4, 2), (4, 16, 15, 3.4, 0)] ]
  SLever down -> render 32 64
    [ Bar Grey 4 16 20 8 16 44 8, Bar Grey 2 16 24 2.4 16 40 2.4
    , Cap Grey 9 16 32 2.6 (if down then 17 else 15) (if down then 52 else 12) 2, Ell Red 9 (if down then 17 else 15) (if down then 53 else 11) 4 4 ]
  SFace lit -> render 64 64
    ([ Ell Stone 5 32 32 27 30, Ell Stone 8 32 30 23 26, Cap Stone 6 32 24 3 32 36 5, Cap Stone 9 14 20 3 27 23 3, Cap Stone 9 50 20 3 37 23 3
     , Ell Stone 1 22 27 5 3.4, Ell Stone 1 42 27 5 3.4, Ell Stone 3 32 47 13 9, Ell Stone 0.6 32 47 11 7 ]
     ++ (if lit then [Glow Fire 6 32 47 11 7, Glow Fire 11 32 48 6 4, Glow Fire 9 22 27 2.4 2, Glow Fire 9 42 27 2.4 2] else [Glow Fire 3 32 49 5 2.4]))
  STorch f -> render 32 64
    [ Bar Grey 4 16 60 3 16 34 5, Cap Brown 5 16 36 4 16 28 5
    , Glow Fire 4 (15 + j f) 20 8 13, Glow Fire 8 (16 - j f) 23 5 8, Glow Fire 11 16 25 3 4 ]
  SFire f -> render 32 32 [Glow Fire 3 16 16 14 13, Glow Fire 7 (15 + j f) (16 - j f) 9 9, Glow Fire 11 16 16 5 5]
  -- A star of ice needles, turning as it flies.
  SFrost f -> render 32 32 (Glow Blue 4 16 16 12 12 : [ Bar Sky 10 16 16 2.4 (16 + 15 * cos a) (16 + 15 * sin a) 0.5 | k <- [0 .. 5], let a = (k + 0.5 * j f) * pi / 3 ] ++ [Glow Sky 10 16 16 5 5])
  -- An ironbound can only be frozen while its visor is open.
  SIce s' -> let t = sprite (case s' of SMob LIronbound f -> SAgape f; _ -> s') in t { tPix = U.imap (iced (tW t)) (tPix t) }
  SGold -> render 32 32 coins
  SLure f -> render 32 32 ([ Glow Teal 5 16 21 16 11 | f == 2 ] ++ coins ++ concat [ [Ell Red 3 x 25 2.4 1.7, Glow Fire 10 x 25 1.3 1.1] | f >= 1, x <- [12, 20] ])
  SPotion -> render 32 32 [Ell Red 8 16 23 7 7, Cap Sky 9 16 16 2.5 16 11 2.5, Cap Brown 8 16 10 2.6 16 8 2.6, Glow Grey 12 13 20 1.6 2]
  SRelic -> render 32 32
    [ Glow Violet 2 16 15 15 14, Cap Gold 8 16 28 6 16 28 6, Cap Gold 9 16 26 2 16 17 2
    , Ell Gold 9 16 11 9 8, Glow Violet 9 16 6 7 2.5 ]
  SStool -> render 32 32 [Bar Brown 3 8 12 1.6 5 31 1.4, Bar Brown 3 24 12 1.6 27 31 1.4, Bar Brown 4 16 12 1.6 16 31 1.4, Ell Brown 4 16 10 13 4.6, Ell Brown 7 16 8 13 4]
  STankard -> render 32 32 [Bar Brown 5 23 14 1.6 28 18 1.6, Bar Brown 5 28 18 1.6 23 25 1.6, Cap Brown 6 15 14 8 15 25 8, Bar Grey 7 6 17 1.2 24 17 1.2, Bar Grey 7 6 26 1.2 24 26 1.2, Ell Bone 11 15 9 8.4 3.6]
  SCandle f -> render 32 32 [Ell Gold 5 16 29 9 2.6, Cap Bone 9 16 18 2.6 16 27 2.8, Glow Fire 6 (16 + j f * 0.3) 11 3 6, Glow Fire 11 16 12.5 1.6 3.4]
  -- Three candles on a tall iron stand.
  SCandles f -> render 32 128 ([Cap Grey 4 16 122 1.6 16 36 1.6, Ell Grey 4 16 124 9 3, Bar Grey 5 5 36 1.4 27 36 1.4]
    ++ concat [ [Cap Bone 9 x (y + 14) 2 x 33 2.2, Glow Fire 6 (x + j f * 0.3) (y + 6) 2.6 6, Glow Fire 11 x (y + 7.5) 1.4 3.4] | (x, y) <- [(5.5, 6), (16, 0), (26.5, 6)] ])
  SLamp f -> render 32 64 [ Bar Grey 4 16 0 0.8 16 32 0.8, Glow Fire (7 + j f * 0.4) 16 47 7 9, Glow Fire 11 16 (48 + j f * 0.3) 3 5
    , Bar Grey 4 8 38 1 8 58 1, Bar Grey 4 24 38 1 24 58 1, Cap Grey 5 9 37 2.4 23 37 2.4, Cap Grey 4 16 32 2 16 35 5, Cap Grey 5 9 59 2.2 23 59 2.2 ]
  SHearth f -> render 64 64 ([Cap Brown 3 8 58 4.4 56 60 4.4, Cap Brown 4 14 61 4 50 55 4]
    ++ [ Glow Fire b (x + way * j f) (46 - h) (6 + w) (h + 12) | (x, h, w, b, way) <- [(16, 2, 2, 3, 1), (48, 4, 2, 3, -1), (32, 14, 6, 3, -1), (24, 6, 3, 6, 1), (41, 5, 3, 6, 1), (32, 8, 3, 7, 1), (31, 0, 5, 10, -1)] ])
  -- Mail and a helmet on a wooden stand.
  SMail -> render 64 128 ([Cap Brown 4 32 124 2.4 32 60 2.4, Bar Brown 5 18 124 2.4 46 124 2.4, Cap Grey 5 20 48 6 14 66 5, Cap Grey 5 44 48 6 50 66 5, Cap Grey 6 32 50 12.5 32 80 12, Ell Grey 4 32 90 13.5 6]
    ++ [ Glow Grey (3 + 3 * hash 39 a b) (20.5 + 3 * fromIntegral a + (if odd b then 1.5 else 0)) (45 + 3.4 * fromIntegral b) 0.9 0.9 | b <- [0 .. 13 :: Int], a <- [0 .. 7 :: Int] ]
    ++ [Bar Brown 5 20 76 2 44 76 2, Ell Grey 8 32 24 9 11, Bar Grey 2 26 24 1.2 38 24 1.2, Bar Grey 9 32 14 1.4 32 34 1.4])
  SWarrior m i k -> warriorImages V.! fromEnum m V.! i V.! k
  SMob l FCorpse -> corpse l
  SMob LRat f -> render 64 64 (rat f)
  SMob LMimic f -> render 64 64 (mimic f)
  SMob LWolf f -> render 128 64 (wolf f)
  SMob LIronbound f -> render 64 128 (figure LIronbound f ++ runes 3)
  SMob l f -> render 64 128 (figure l f)
  SCharged f -> render 64 128 (figure LIronbound f ++ [Glow Violet 4 32 52 8 9] ++ runes 11)
  -- Nothing inside but a glow, with the visor hanging at the throat.
  SAgape f -> render 64 128 (figure LIronbound f ++ runes 1
    ++ [Ell Grey 0 32 21 7.6 9.4, Glow Fire 3 32 21 5.4 6.6, Glow Fire 9 32 21 2.6 3.4, Cap Grey 8 25 35 3.4 39 35 3.4, Bar Grey 0 26 35 0.9 38 35 0.9])
  where
    coins = [ Ell Gold (8 + 4 * hash 21 i 0) (6 + 20 * hash 22 i 0) (29 - 8 * hash 23 i 0 * (1 - abs (hash 22 i 0 - 0.5) * 2)) 3.2 2 | i <- [0 .. 26] ]
    -- Strokes cut into an ironbound's breastplate and shoulders.
    runes b = [ Bar Violet b x1 y1 1 x2 y2 1 | (x1, y1, x2, y2) <- [(32, 44, 32, 62), (32, 47, 26, 53), (32, 47, 38, 53), (26, 53, 32, 59), (38, 53, 32, 59), (17, 37, 17, 44), (47, 37, 47, 44)] ]
    j f = if even (f :: Int) then 1.5 else -1.5
    trunk r = [Cap r 5 33 122 5 31 60 3, Cap r 5 31 80 2 18 56 1.5, Cap r 5 32 76 2 46 52 1.5]

leaves :: Ramp -> Float -> Int -> [(Float, Float, Float, Float)] -> [Prim]
leaves r b seed blobs = concat
  [ Foliage r (b - 2.5) cx (cy + 3) rx ry :
    [ Foliage r (b + 1.5 * hash 32 i seed) (cx + (hash 33 i k - 0.5) * rx * 1.3) (cy + (hash 34 i k - 0.6) * ry * 1.3) (rx * 0.5) (ry * 0.45)
    | i <- [0 .. 4], let k = seed * 10 + n ]
  | (n, (cx, cy, rx, ry)) <- zip [0 ..] blobs ]

rat :: MobFrame -> [Prim]
rat f =
  [ Cap Skin 5 50 50 2 60 (44 + s) 1, leg 24 (-s), leg 44 s
  , Cap Brown 5 26 46 9 44 47 11, leg 20 s, leg 40 (-s)
  , Cap Brown 6 20 (44 - up) 7 12 (48 - up) 3.5
  , Ell Skin 6 22 (36 - up) 3.5 4, Ell Skin 5 8.5 (48 - up) 1.6 1.4
  , Glow Red 9 15 (43 - up) 1.6 1.6 ] ++ [ Bar Bone 13 12 (50 - up) 1.2 11 (55 - up) 0.8 | f == FStrike ]
  where
    s = case f of FWalkA -> 4; FWalkB -> -4; _ -> 0
    up = case f of FWindup -> 5; FStrike -> -1; _ -> 0
    leg x d = Cap Brown 3 x 54 3 (x + d) 62 1.8

-- | Side on, facing left like the rat, but head on to attack.
wolf :: MobFrame -> [Prim]
wolf f = case f of
  FWindup -> headOn 6 0
  FStrike -> headOn (-4) 1
  _ ->
    [ Cap Grey 6 96 27 4 114 (38 + s * 0.5) 2, leg 46 (-s), leg 88 s
    , Cap Grey 7 44 31 11 70 30 9, Cap Grey 7 70 30 9 92 30 8.5, Cap Grey 5 46 22 4 88 23 3
    , leg 40 s, leg 94 (-s)
    , Cap Grey 8 42 27 9 28 20 7, Cap Grey 8 26 20 7 11 25 3, Ell Grey 1 8.5 23.5 2 1.8, Bar Grey 1 10 28 0.7 22 27 0.7
    , Cap Grey 6 29 15 3 32 5 0.8, Cap Grey 8 25 15 3 25 5 0.8, Glow Gold 10 21 18 1.7 1.4 ]
  where
    s = case f of FWalkA -> 7; FWalkB -> -7; _ -> 0
    leg x d = Cap Grey 6 x 36 4.5 (x + d) 61 1.8
    -- Crouched low, or springing with jaws open.
    headOn dy gape =
      [ Cap Grey 6 56 (32 + dy) 6 52 61 2.6, Cap Grey 6 72 (32 + dy) 6 76 61 2.6
      , Ell Grey 6 64 (30 + dy) 15 14, Ell Grey 5 64 (22 + dy) 11 9
      , Cap Grey 7 56 (18 + dy) 4 51 (6 + dy) 0.8, Cap Grey 7 72 (18 + dy) 4 77 (6 + dy) 0.8
      , Ell Grey 9 64 (24 + dy) 11 10, Ell Grey 10 64 (31 + dy) 6.5 (6 + gape), Ell Grey 1 64 (27 + dy) 2.8 1.8
      , Glow Gold 11 58.5 (21 + dy) 2 1.5, Glow Gold 11 69.5 (21 + dy) 2 1.5, Ell Red 3 64 (33 + dy + gape) 4.6 (1.6 + 3 * gape) ]
      ++ [ Bar Bone 13 (64 + x) (31.5 + dy) 1.1 (64 + x) (34 + dy + gape) 0.4 | x <- [-3.4, -1.2, 1.2, 3.4] ]

-- | A heap of gold with a mouth.
mimic :: MobFrame -> [Prim]
mimic f =
  [ Cap Red 4 14 50 3 (5 - s) 61 2, Cap Red 4 50 50 3 (59 + s) 61 2, Ell Gold 5 32 52 25 11 ]
  ++ [ Ell Gold (7 + 4 * hash 24 i 0) (9 + 46 * hash 25 i 0) (60 - 13 * hash 26 i 0) 4 2.4 | i <- [0 .. 40] ]
  ++ [ Ell Red 2 32 (45 - open * 0.5) 18 (4 + open), Cap Red 7 32 (47 + open * 0.3) 4 (28 + s) (51 + open * 0.4) 3
     , Ell Gold 6 32 (37 - open * 1.5) 20 8 ]
  ++ [ Ell Gold (8 + 4 * hash 27 i 0) (14 + 36 * hash 28 i 0) (40 - open * 1.5 - 9 * hash 29 i 0) 4 2.4 | i <- [0 .. 26] ]
  ++ [ Bar Bone 12 x (42 - open * 1.2) 1.8 x (47 - open * 0.8) 0.3 | x <- [18, 23 .. 46] ]
  ++ [ Bar Bone 12 x (50 + open * 0.5) 1.8 x (45 + open * 0.3) 0.3 | x <- [20.5, 25.5 .. 45] ]
  ++ [ Glow Fire 10 x (34 - open * 1.5) 2.6 2.2 | x <- [25, 39] ]
  where
    s = case f of FWalkA -> 3; FWalkB -> -3; _ -> 0
    open = case f of FWindup -> 9; FStrike -> 2; FWalkA -> 4; FWalkB -> 3; _ -> 1 :: Float

-- | Upright figures: 64x128, feet at the bottom, facing the viewer.
figure :: Look -> MobFrame -> [Prim]
figure l f = case l of
  LSkeleton -> []  -- shown as 'SWarrior' instead
  LGhoul -> legs Moss 4 5 3.6 ++ [Cap Brown 3 32 70 10 32 80 10]
    ++ [Cap Moss 6 32 42 11 32 66 9, Cap Brown 4 27 46 6 25 66 5, Ell Red 4 37 56 4 6] ++ arms Moss 6 4 3
    ++ [Cap Moss 6 32 30 4 32 26 4, Ell Moss 7 32 20 8 10, eye Fire 28 18, eye Fire 36 18, Ell Red 2 32 26 4 2.4]
  LLich -> robe Violet 4 ++ arms Violet 5 5 4 ++ skull
    ++ [Glow Teal 10 28.5 19 1.8 1.8, Glow Teal 10 35.5 19 1.8 1.8]
    ++ [ Bar Gold 9 (24 + 4 * fromIntegral i) 12 1.8 (24 + 4 * fromIntegral i) 5 0.4 | i <- [0 .. 4 :: Int] ]
    ++ [Bar Gold 8 23 12 1.8 41 12 1.8] ++ staff
  LWraith -> [ Foliage Grey (4 - i * 0.5) (32 + 3 * sin (i * 2 + s)) (78 + i * 10) (13 - i * 1.6) 12 | i <- [0 .. 4] ]
    ++ [Cap Grey 4 32 44 11 32 78 11] ++ [ Bar Grey 3 (32 + x * 0.6) 50 0.8 (32 + x) 94 1.4 | x <- [-9, -2, 6] ] ++ arms Grey 5 4.6 2.6
    ++ [Cap Grey 5 32 20 10 32 33 11, Ell Grey 0 32 23 6.6 9.5, Glow Sky 12 29 22 1.9 1.3, Glow Sky 12 35 22 1.9 1.3]
  LCaller -> robe Moss 3 ++ arms Moss 4 5 4 ++ [Ell Moss 4 32 20 11 13.5] ++ skull ++ [Glow Leaf 11 28.5 19 1.6 1.6, Glow Leaf 11 35.5 19 1.6 1.6]
    ++ [Bar Bone 7 32 44 1 32 60 1, Ell Bone 9 32 60 3 3.4] ++ staff ++ [ Glow Leaf 8 x y 6 6 | f == FWindup, (x, y) <- [(lhx, lhy), (hx, hy)] ]
  -- Armour with nobody in it, and a sword to match.
  LIronbound -> legs Grey 4 6.4 5 ++ [ Ell Grey 6 (32 + x + way * s * 0.7) 97 5.6 5 | (x, way) <- [(-6, -1), (6, 1)] ] ++ [Ell Grey 5 (25 - s) (123 - abs s * 0.6) 5.4 3.8, Ell Grey 6 (39 + s) 123 5.4 3.8]
    ++ [Cap Grey 4 32 66 12 32 78 13, Cap Grey 6 32 44 14 32 60 12.5, Bar Brown 4 20 70 2 44 70 2]
    ++ arms Grey 5 5.4 4.6 ++ [Ell Grey 7 17.5 41 8.5 7.4, Ell Grey 6 46.5 41 8.5 7.4]
    ++ [Cap Grey 5 32 32 6 32 35 6, Cap Grey 7 32 16 9 32 26 9, Bar Grey 9 32 7 1.2 32 34 1.2, Bar Grey 0 24 20 1.5 40 20 1.5]
    ++ case f of
         FWindup -> [Bar Stone 8 hx hy 3.6 6 3 2, Bar Grey 5 (hx - 6) (hy - 9) 1.8 (hx - 9) (hy + 5) 1.8]
         FStrike -> [Bar Stone 8 hx hy 4 14 100 2.4]
         _ -> [Bar Stone 7 hx hy 3.4 58 (hy - 44) 2, Bar Grey 5 (hx - 7) (hy - 4) 1.8 (hx + 9) (hy - 1) 1.8]
  LElder -> robe Blue 5 ++ arms Blue 6 4.5 3.5 ++ headOf Bone ++ [Ell Bone 9 32 32 5.5 9, Bar Gold 8 24 68 1.8 40 68 1.8] ++ staff
  LVillager n | odd n -> robe (dress n) 6 ++ [Cap (dress (n + 3)) 7 32 42 9 32 58 7] ++ arms (dress n) 7 3.4 2.6 ++ headOf (hair n) ++ [Cap (hair n) 5 24 20 3 23 34 2.4, Cap (hair n) 5 40 20 3 41 34 2.4]
              | otherwise -> legs Brown 4 4.6 3.4 ++ [Cap (dress n) 6 32 42 10.5 32 68 9, Bar Brown 3 22 70 2 42 70 2] ++ arms (dress n) 6 4 3 ++ headOf (hair n)
  LInnkeeper -> legs Brown 4 5.4 4 ++ [Cap Tan 7 32 44 12.5 32 64 13.5, Ell Tan 6 32 70 14 9, Bar Bone 11 32 50 8 32 94 11, Bar Bone 9 20 70 1.4 44 70 1.4] ++ arms Tan 7 5 4
    ++ headOf Brown ++ [Ell Brown 5 32 26 5.6 2.2, Bar Bone 12 41 38 3 45 58 3.4]
  LMerchant -> robe Teal 6 ++ [Cap Red 5 32 44 8 32 62 7, Bar Gold 9 23 68 2 41 68 2, Ell Brown 5 42 74 4 5] ++ arms Teal 7 4.6 3.6 ++ headOf Grey ++ [Ell Grey 9 32 29 5 5.6, Cap Red 5 23 12 3.4 41 12 3.4, Ell Red 6 32 9 9 6]
  LAcolyte -> robe Bone 7 ++ arms Bone 8 5 4 ++ [Ell Bone 6 32 20 10.6 12.6] ++ headOf Brown ++ [Bar Gold 9 27 40 1.8 26 112 2.2, Bar Gold 9 37 40 1.8 38 112 2.2, Glow Fire 8 32 52 2.6 5]
  LPatron n -> [Bar Brown 3 22 100 1.6 19 126 1.6, Bar Brown 3 42 100 1.6 45 126 1.6, Ell Brown 5 32 101 14 4.4]
    ++ [ Cap leg 5 x 98 5.4 (x + d) 101 5.2 | (x, d) <- [(27, -2), (37, 2)], let leg = if odd n then dress n else Brown ]
    ++ [ Cap (if odd n then dress n else Brown) 5 x 102 5 x 117 3.8 | x <- [24.5, 39.5] ] ++ [ Ell Brown 3 x 122 5 4 | x <- [23.5, 40.5] ]
    ++ map (lowered 27) ([Cap (dress n) 6 32 42 10.5 32 66 9.5] ++ [ Cap (dress (n + 3)) 7 32 43 8.5 32 56 7 | odd n ] ++ headOf (hair n)
      ++ concat [ [Cap (hair n) 5 24 20 3 23 34 2.4, Cap (hair n) 5 40 20 3 41 34 2.4] | odd n ] ++ arms (dress n) 7 3.8 3
      ++ [Cap Brown 7 (hx - 4) (hy - 4) 3.6 (hx - 4) (hy + 2) 3.6, Ell Bone 11 (hx - 4) (hy - 7) 3.6 1.6])
  LRat -> rat f
  LMimic -> mimic f
  LWolf -> wolf f
  where
    s = case f of FWalkA -> 5; FWalkB -> -5; _ -> 0
    hostile = l `elem` monsters
    eye r x y = Glow r 9 x y 1.7 1.5
    legs r b hi lo =
      [ Cap r b 27 72 hi (26 - s * 0.4) 97 lo, Cap r b (26 - s * 0.4) 97 lo (26 - s) (121 - abs s * 0.6) lo, Ell Brown 3 (25 - s) (123 - abs s * 0.6) 5 3.4
      , Cap r (b + 1) 37 72 hi (38 + s * 0.4) 97 lo, Cap r (b + 1) (38 + s * 0.4) 97 lo (38 + s) 121 lo, Ell Brown 3 (39 + s) 123 5 3.4 ]
    robe r b = Cap r b 32 44 10 32 62 9 : Cap r b 32 66 10 32 112 17 : Ell r (b - 2) 32 118 17 7
      : [ Bar r (b - 1) (32 + x * 0.5) 70 1.4 (32 + x) 120 2.2 | x <- [-11, -3 + s * 0.6, 7 + s * 0.6] ]
    (hx, hy) = case f of
      _ | LPatron _ <- l -> if f == FWindup then (40, 35) else (46, 60)
      FWindup -> (52, 14); FStrike | hostile -> (40, 62)
      _ | l == LGhoul -> (46, 50 + s); _ -> (48, 74 - s)
    arms r b hi lo =
      [ Cap r b 21 42 hi 17 58 lo, Cap r b 17 58 lo lhx lhy lo, Ell handR 7 lhx lhy 3 3.4
      , Cap r (b + 1) 43 42 hi ex ey lo, Cap r (b + 1) ex ey lo hx hy lo, Ell handR 8 hx hy 3 3.4 ]
    (lhx, lhy) = if l == LGhoul then (20, 48 - s) else (17 - s * 0.4, 74 + s)
    (ex, ey) | LPatron _ <- l = (50, 54)
             | otherwise = if f == FWindup then (52, 32) else (47, 58)
    handR = case l of LLich -> Bone; LGhoul -> Moss; LWraith -> Bone; LCaller -> Bone; LIronbound -> Grey; _ -> Skin
    skull = [ Cap Bone 6 32 28 4 32 30 3.6, Ell Bone 8 32 19 7.6 8.6, Ell Grey 2 28.5 19 2.4 2.6, Ell Grey 2 35.5 19 2.4 2.6
            , Ell Grey 2 32 23.5 1.2 1.6, Bar Grey 4 28 28 0.8 36 28 0.8 ]
    headOf h = [ Cap Skin 6 32 32 4 32 28 4, Ell h 5 32 17 8.4 9.4, Ell Skin 9 32 21 6.6 8.4, Ell h 6 32 12.5 7.2 4
               , Ell Grey 1 29 20 1.3 1.1, Ell Grey 1 35 20 1.3 1.1, Ell Skin 7 32 23.4 1.4 2, Bar Red 5 29.6 27 0.8 34.4 27 0.8 ]
    staff = [Bar Brown 7 hx 122 1.6 hx (hy - 44) 1.6, Glow (case l of LLich -> Teal; LCaller -> Leaf; _ -> Gold) 8 hx (hy - 46) 4 4.4]
    dress n = [Red, Leaf, Blue, Tan, Teal, Olive] !! (n `mod` 6)
    hair n = [Brown, Gold, Grey, Red] !! (n `div` 2 `mod` 4)

corpse :: Look -> Texture
corpse LRat = render 64 64 [Cap Brown 4 22 56 7 44 57 8, Cap Brown 5 16 57 5 10 59 3, Cap Skin 5 50 58 1.6 61 60 1, Ell Red 5 30 62 14 2]
corpse LWolf = render 128 32 [ Ell Red 3 58 29 30 3, Cap Stone 4 86 25 5 112 28 2, Cap Stone 5 44 23 8 82 24 7, Cap Stone 4 46 27 3 34 30 1.6, Cap Stone 4 80 28 3 96 30 1.6
                              , Cap Stone 6 34 24 6 18 28 3, Cap Stone 5 36 19 2.6 40 13 0.8, Ell Grey 1 15.5 27.5 1.8 1.6 ]
corpse LMimic = render 64 64 ([Ell Red 3 32 61 26 3, Cap Red 5 32 58 4 46 61 2.4] ++ [ Ell Gold (6 + 4 * hash 24 i 1) (7 + 50 * hash 25 i 1) (62 - 7 * hash 26 i 1) 4 2 | i <- [0 .. 26] ] ++ [ Bar Bone 11 x 58 1.6 (x + 2) 53 0.3 | x <- [18, 24, 37, 43] ])
corpse LWraith = render 128 32 ([ Foliage Grey (4 + 2 * hash 35 i 0) (30 + 68 * hash 36 i 0) 27 13 5 | i <- [0 .. 7] ] ++ [Glow Sky 7 64 26 5 2])
corpse l = render 128 32 ([ Ell Red 3 50 28 34 4 | l /= LIronbound ] ++ map lie (figure l FIdle))
  where
    -- Swap axes so the figure lies on its back, then squash it a little.
    fx y = y; fy x = 20 + (x - 32) * 0.42
    lie p = case p of
      Cap r b x1 y1 r1 x2 y2 r2 -> Cap r b (fx y1) (fy x1) (r1 * 0.75) (fx y2) (fy x2) (r2 * 0.75)
      Bar r b x1 y1 r1 x2 y2 r2 -> Bar r b (fx y1) (fy x1) (r1 * 0.75) (fx y2) (fy x2) (r2 * 0.75)
      Ell r b cx cy rx ry -> Ell r b (fx cy) (fy cx) ry (rx * 0.6)
      Foliage r b cx cy rx ry -> Foliage r b (fx cy) (fy cx) ry (rx * 0.6)
      Glow _ _ cx cy rx ry -> Ell Grey 2 (fx cy) (fy cx) ry (rx * 0.6)

data SwingDir = SwingDown | SwingUp | SwingLeft | SwingRight
  deriving (Eq, Show, Read, Enum, Bounded)

-- | Grouped by kind, each from worst to best. Saved games name these.
data Weapon
  = IronSword | SteelSword | SilverSword
  | IronMace | SteelMace | SilverMace
  | IronDagger | SteelDagger | SilverDagger
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data WeaponKind = Sword | Mace | Dagger deriving (Eq, Show, Enum, Bounded)

data Material = Iron | Steel | Silver deriving (Eq, Ord, Show, Enum, Bounded)

weaponMake :: Weapon -> (WeaponKind, Material)
weaponMake w = case w of
  IronSword -> (Sword, Iron); SteelSword -> (Sword, Steel); SilverSword -> (Sword, Silver)
  IronMace -> (Mace, Iron); SteelMace -> (Mace, Steel); SilverMace -> (Mace, Silver)
  IronDagger -> (Dagger, Iron); SteelDagger -> (Dagger, Steel); SilverDagger -> (Dagger, Silver)

weaponFrames :: Int
weaponFrames = 7

-- | Frames of raising a guard; the last is held.
guardFrames :: Int
guardFrames = 7

-- | What the hand with the weapon is doing, and how far along it is.
data Pose = AtRest | Swung SwingDir Int | Guarding Int

-- | First-person weapon, full screen.
weaponFrame :: Weapon -> Pose -> Texture
weaponFrame w pose = weaponImages V.! fromEnum w V.! case pose of
  AtRest -> 0
  Guarding i -> 1 + max 0 (min (guardFrames - 1) i)
  Swung d i -> 1 + guardFrames + fromEnum d * weaponFrames + max 0 (min (weaponFrames - 1) i)

weaponImages :: V.Vector (V.Vector Texture)
weaponImages = V.fromList [ V.fromList (heldWeapon w restHand restTip : guards w ++ swings w) | w <- [minBound .. maxBound] ]

restHand, restTip :: (Float, Float)
restHand = (252, 196)
restTip = (214, 78)

-- | Bringing a weapon up across the body. Short ones are held further over.
guards :: Weapon -> [Texture]
guards w = [ heldWeapon w (mix restHand hand t) (mix restTip tip t) | i <- [1 .. guardFrames], let u = fromIntegral i / fromIntegral guardFrames, let t = 1 - (1 - u) * (1 - u) ]
  where
    (hand, tip) = case fst (weaponMake w) of
      Dagger -> ((212, 150), (74, 102))
      _ -> ((236, 152), (92, 102))
    mix (x, y) (x', y') t = (x + (x' - x) * t, y + (y' - y) * t) :: (Float, Float)

swings :: Weapon -> [Texture]
swings w =
  [ heldWeapon w (path hand t) (path tip t)
  | d <- [minBound .. maxBound], let (hand, tip) = keys d
  , i <- [0 .. weaponFrames - 1], let t = fromIntegral i / fromIntegral (weaponFrames - 1) ]
  where
    path (a, b, c) t
      | t < 0.5 = mix a b (t * 2)
      | otherwise = mix b c (t * 2 - 1)
    mix (x, y) (x', y') t = (x + (x' - x) * t, y + (y' - y) * t) :: (Float, Float)
    keys d = case d of
      SwingDown  -> (((236, 120), (196, 176), (170, 250)), ((262, -10), (150, 58), (96, 210)))
      SwingUp    -> (((214, 230), (188, 188), (200, 236)), ((190, 150), (162, 66), (180, 130)))
      SwingLeft  -> (((290, 170), (196, 176), (70, 205)),  ((330, 50), (120, 84), (-40, 120)))
      SwingRight -> (((60, 190), (150, 178), (290, 205)),  ((-30, 90), (190, 80), (350, 110)))

castFrames :: Int
castFrames = 9

-- | The left hand casting: thrust up from below, held, then lowered.
-- Drawn at the screen's bottom left; covers its left half.
castFrame :: Int -> Texture
castFrame i = castImages V.! max 0 (min (castFrames - 1) i)

castImages :: V.Vector Texture
castImages = V.fromList [ render 160 200 (map (lowered d) arm) | d <- [34, 8, 0, 0, 2, 8, 24, 48, 76] ]
  where
    -- The back of an open left hand, thumb towards the middle of the screen.
    arm = [ Cap Brown 5 58 262 24 86 194 14, Cap Brown 7 82 194 13.5 88 188 13, Cap Skin 6 88 184 8.5 94 166 10.5, Ell Skin 7 95 160 12.5 12 ]
      ++ [ Cap Skin 7 103 168 5 113 156 4, Cap Skin 8 113 156 4 119 145 2.8 ]
      ++ concat [ [Cap Skin 7 bx by 3.6 mx my 3.3, Cap Skin 8 mx my 3.3 tx ty 2.4]
                | (bx, by, mx, my, tx, ty) <- [(86, 156, 80, 143, 77, 132), (92, 152, 89, 137, 88, 123), (98, 152, 99, 136, 101, 122), (104, 155, 108, 141, 112, 129)] ]

-- | A weapon in the right hand, given where the hand is and where the tip of
-- a sword would be. Shorter weapons stop short of it.
heldWeapon :: Weapon -> (Float, Float) -> (Float, Float) -> Texture
heldWeapon weapon (hx, hy) (tx, ty) = render 320 200 $
  [ Cap Skin 5 px py 8 (px + 10) (py + 13.5) 7.5
  , Cap Brown 5 (hx + 46) (hy + 62) 21 (px + 11) (py + 15) 10.5
  , Cap Brown 7 (px + 4) (py + 17) 3.4 (px + 17) (py + 9) 3.4 ] ++ business ++
  [ Ell trim 8 (hx - ux * 14) (hy - uy * 14) 5 5, Cap Skin 6 px py 8.5 (hx + ux * 2) (hy + uy * 2) 7 ]
  -- The fingers wrap across the grip from the palm, on the side the arm is
  -- on, and the thumb lies along it.
  ++ [ cap Skin 8 k (4 * side) 3.4 k (-7 * side) 3.4 | k <- [-6, -1, 4, 9] ]
  ++ [ cap Skin 7 (-4) (9 * side) 4 7 (7 * side) 3.2 ]
  where
    side = if ux * 62 - uy * 46 >= 0 then 1 else -1
    (px, py) = place (-3) (7 * side)  -- the palm
    (kind, material) = weaponMake weapon
    (metal, shine, trim) = case material of
      Iron -> (Stone, 6, Stone)
      Steel -> (Grey, 8, Gold)
      Silver -> (Sky, 11, Blue)
    business = case kind of
      Sword -> blade len 6 4.4 ++ [grip, guard 15]
      Dagger -> blade (len * 0.56) 5 3.4 ++ [grip, guard 10]
      Mace ->
        [ bar Brown 6 (-12) 0 3.4 (len * 0.7) 0 3, grip
        , cap trim 7 (len * 0.56) 0 4.4 (len * 0.6) 0 4.4
        , cap metal shine (len * 0.66) 0 8 (len * 0.86) 0 8 ]
        -- Flanges, the middle one facing the viewer.
        ++ concat [ [ bar metal (shine + b) (len * 0.6) (o * 0.5) 2 (len * 0.7) o r, bar metal (shine + b) (len * 0.7) o r (len * 0.83) o r
                    , bar metal (shine + b) (len * 0.83) o r (len * 0.92) (o * 0.4) 2 ]
                  | (o, r, b) <- [(-13, 4, 1), (13, 4, -2), (0, 3, 3)] ]
        ++ [ cap metal (shine + 1) (len * 0.92) 0 3.4 (len * 0.97) 0 1.4 ]
    blade l r r' = [ bar metal shine 12 0 r (l - 12) 0 r', bar metal (shine + 1) (l - 12.5) 0 r' l 0 0.4 ]
    grip = cap Brown 5 (-12) 0 4 12 0 4
    guard w = cap trim 8 14 (-w) 3 14 w 3
    -- Shapes placed by distance along the weapon from the hand, and to its side.
    cap r b a o ra a' o' ra' = let (x, y) = place a o; (x', y') = place a' o' in Cap r b x y ra x' y' ra'
    bar r b a o ra a' o' ra' = let (x, y) = place a o; (x', y') = place a' o' in Bar r b x y ra x' y' ra'
    place a o = (hx + ux * a - uy * o, hy + uy * a + ux * o)
    len = max 1 (sqrt ((tx - hx) ^ (2 :: Int) + (ty - hy) ^ (2 :: Int)))
    ux = (tx - hx) / len; uy = (ty - hy) / len
