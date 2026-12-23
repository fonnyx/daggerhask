-- | The surface: rolling hills, the village of Harrowmere, and the crypt.
module Daggerhask.Overworld (buildWilds, Site (..), sites, siteAt) where

import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import Daggerhask.Noise
import Daggerhask.Palette
import Daggerhask.Sprites
import Daggerhask.Texture (Tex (..))
import Daggerhask.World

cells :: Int
cells = 128

cellM, side :: Float
cellM = 4
side = fromIntegral cells * cellM

villageCentre :: (Float, Float)
villageCentre = (256, 256)

-- | A crypt entrance: position, name, and direction from the village.
data Site = Site { stX, stZ :: !Float, stName, stWhere :: String }

-- | The story's crypt comes first; jobs use the others.
sites :: [Site]
sites =
  [ Site 256 376 "Crypt of Veldrane" "to the north"
  , Site 404 296 "The Sunken Barrow" "to the east"
  , Site 108 228 "Saint Orrin's Hollow" "to the west"
  , Site 336 108 "The Drover's Tomb" "to the south-east" ]

siteAt :: Int -> Site
siteAt i = sites !! max 0 (min (length sites - 1) i)

data Facing = North | South | East | West deriving (Eq)

data Building = Building
  { bX, bZ :: !Float      -- ^ centre
  , bNX, bNZ :: !Int      -- ^ size in 3 m bays
  , bStories :: !Int
  , bFacing :: !Facing
  , bStone :: !Bool
  , bUse :: !Service
  , bName :: String
  }

bay :: Float
bay = 3

buildings :: [Building]
buildings = zipWith dress [0 ..] (mainStreet ++ crossStreet)
  where
    mainStreet = [ (256 + s * 14, z, 3, 3 + hashI 2 5 (round z) (round s), if s > 0 then West else East)
                 | z <- [208, 223, 238, 274, 289, 304], s <- [-1, 1] ]
    crossStreet = [ (x, 256 + s * 14, 3 + hashI 2 6 (round x) (round s), 3, if s > 0 then South else North)
                  | x <- [208, 224, 288, 304], s <- [-1, 1] ]
    dress :: Int -> (Float, Float, Int, Int, Facing) -> Building
    dress i (x, z, nx, nz, f) =
      let (use, name, stone) = case i of
            4 -> (Tavern, "The Drowned Lantern", False)
            5 -> (Store, "Oswin's Provisions", False)
            7 -> (Temple, "Chapel of the Quiet Flame", True)
            _ -> (House, "a locked house", hash 7 i 0 > 0.65)
      in Building x z nx nz (1 + hashI 2 8 i 0) f stone use name

cryptHouses :: [Building]
cryptHouses = [ Building x (z + 4) 3 2 1 South True (EnterCrypt i) name | (i, Site x z name _) <- zip [0 ..] sites ]

halfX, halfZ :: Building -> Float
halfX b = fromIntegral (bNX b) * bay / 2
halfZ b = fromIntegral (bNZ b) * bay / 2

buildWilds :: Level
buildWilds = Level
  { lvArea = Wilds
  , lvChunks = mkChunks 32 (terrain ++ concatMap buildingTris (cryptHouses ++ buildings))
  , lvFloor = groundAt
  , lvCeil = \_ _ -> 1e6
  , lvSolid = solid
  , lvProps = plants ++ clutter
  , lvObstacles = obstaclesNear
  , lvPortals = [ Portal x z (bUse b) (bName b) | b <- cryptHouses ++ buildings, let (x, z) = doorOf b ]
  , lvDoors = V.empty
  , lvSpawns = (LElder, 259, 252) : [ (LVillager i, 256 + 3 * sin (fromIntegral i * 2), 216 + fromIntegral i * 13) | i <- [0 .. 5] ]
                 ++ [ (LRat, 256 + dx, 340 + dz) | (dx, dz) <- [(-8, 0), (9, 8), (2, 18)] ]
                 ++ [(LSkeleton, 262, 366)]
  , lvLoot = [(LootGold 15, 296, 262), (LootPotion, 250, 371)]
  , lvStart = (256, 196, 0)
  , lvCell = cellM
  , lvMapCell = mapCell
  }
  where
    solid x z = x < 12 || z < 12 || x > side - 12 || z > side - 12 || any inside near
      where
        near = if abs (x - 256) < 70 && abs (z - 256) < 70 then buildings else cryptHouses
        inside b = abs (x - bX b) < halfX b && abs (z - bZ b) < halfZ b
    mapCell cx cz
      | cx < 0 || cz < 0 || cx >= cells || cz >= cells = 0
      | any (\b -> abs (x - bX b) < halfX b && abs (z - bZ b) < halfZ b) (cryptHouses ++ buildings) = col Red 9
      | otherwise = case groundTex cx cz of
          TCobble -> col Stone 11
          TDirt -> col Tan 8
          TRock -> col Stone 7
          _ -> col Leaf (4 + groundAt x z * 0.25)
      where x = (fromIntegral cx + 0.5) * cellM; z = (fromIntegral cz + 0.5) * cellM

-- Terrain -------------------------------------------------------------------

heights :: U.Vector Float
heights = U.generate ((cells + 1) * (cells + 1)) (\i -> let (z, x) = i `quotRem` (cells + 1) in shape (fromIntegral x * cellM) (fromIntegral z * cellM))
  where
    shape x z =
      let (vx, vz) = villageCentre
          village = blend 64 128 (dist x z vx vz)
          rise = max 0 (min 1 ((z - 320) / 50))
          road = blend 5 26 (abs (x - 256)) * (if z > 150 && z < 384 then 1 else 0)
          flattened = max village (road * 0.8)
          level = 2 + 5 * smooth rise
          rough = let h = hills x z in h + (level - h) * flattened
          -- Level ground around each crypt, at the story's height or its own.
          settle h (i, Site sx sz _ _) = h + ((if i == (0 :: Int) then 7 else max 2 (hills sx sz)) - h) * blend 14 44 (dist x z sx sz)
      in foldl settle rough (zip [0 ..] sites)
    hills x z = 34 * fbm 4 201 6 (x / side * 6) (z / side * 6) - 11 :: Float
    blend lo hi d = 1 - smooth (max 0 (min 1 ((d - lo) / (hi - lo))))
    dist x z a b = sqrt ((x - a) * (x - a) + (z - b) * (z - b))

heightIx :: Int -> Int -> Float
heightIx x z = U.unsafeIndex heights (clampI z * (cells + 1) + clampI x)
  where clampI = max 0 . min cells

-- | Height of the terrain mesh, matching how each cell is triangulated.
groundAt :: Float -> Float -> Float
groundAt x z
  | u > v = a + (b - a) * u + (c - b) * v
  | otherwise = a + (d - a) * v + (c - d) * u
  where
    gx = x / cellM; gz = z / cellM
    ix = ffloor gx; iz = ffloor gz
    u = gx - fromIntegral ix; v = gz - fromIntegral iz
    a = heightIx ix iz; b = heightIx (ix + 1) iz; c = heightIx (ix + 1) (iz + 1); d = heightIx ix (iz + 1)

groundTex :: Int -> Int -> Tex
groundTex cx cz
  | inVillage && (abs (x - 256) < 6 || abs (z - 256) < 6) = TCobble
  | abs (x - 256) < 4 && z < 374 && z > 40 = TDirt
  | or [ abs (x - sx) < 5 && z < sz + 1 && z > sz - 8 | Site sx sz _ _ <- drop 1 sites ] = TDirt
  | inVillage && hash 211 cx cz < 0.3 = TDirt
  | slope > 2.4 = TRock
  | noise 212 32 (x / 24) (z / 24) > 0.5 = TMeadow
  | otherwise = TGrass
  where
    x = (fromIntegral cx + 0.5) * cellM; z = (fromIntegral cz + 0.5) * cellM
    inVillage = abs (x - 256) < 60 && abs (z - 256) < 58
    hs = [heightIx cx cz, heightIx (cx + 1) cz, heightIx (cx + 1) (cz + 1), heightIx cx (cz + 1)]
    slope = maximum hs - minimum hs

terrain :: [Tri]
terrain = concat [ cell cx cz | cz <- [0 .. cells - 1], cx <- [0 .. cells - 1] ]
  where
    cell cx cz = [Tri t a b c, Tri t a c d]
      where
        t = groundTex cx cz
        a = v 0 0; b = v 1 0; c = v 1 1; d = v 0 1
        v i j = Vtx (fromIntegral (cx + i) * cellM) (heightIx (cx + i) (cz + j)) (fromIntegral (cz + j) * cellM)
                    (fromIntegral i * 64) (fromIntegral j * 64) (sun (cx + i) (cz + j))
    -- Sunlight from the south-east on the smoothed slope.
    sun x z =
      let dx = heightIx (x + 1) z - heightIx (x - 1) z
          dz = heightIx x (z + 1) - heightIx x (z - 1)
          ny = 2 * cellM
      in max 0.35 (min 1 (0.22 + 0.78 * (-0.5 * dx + 0.45 * dz + 0.95 * ny) / sqrt (dx * dx + dz * dz + ny * ny)))

-- Buildings -----------------------------------------------------------------

doorOf :: Building -> (Float, Float)
doorOf b = case bFacing b of
  South -> (bX b + off (bNX b), bZ b - halfZ b)
  North -> (bX b + off (bNX b), bZ b + halfZ b)
  East  -> (bX b + halfX b, bZ b + off (bNZ b))
  West  -> (bX b - halfX b, bZ b + off (bNZ b))
  where off n = (fromIntegral (n `div` 2) + 0.5 - fromIntegral n / 2) * bay

buildingTris :: Building -> [Tri]
buildingTris b = concat [wall f | f <- [North, South, East, West]] ++ roof
  where
    x0 = bX b - halfX b; x1 = bX b + halfX b
    z0 = bZ b - halfZ b; z1 = bZ b + halfZ b
    isCrypt = case bUse b of EnterCrypt _ -> True; _ -> False
    (doorX, doorZ) = doorOf b
    y0 = if isCrypt then groundAt doorX (doorZ - 0.5) else minimum [ groundAt x z | x <- [x0, x1], z <- [z0, z1] ]
    storey = 3.2
    top = y0 + storey * fromIntegral (bStories b)
    light f = case f of South -> 0.95; East -> 0.86; West -> 0.66; North -> 0.56
    (plain, windowed, doored)
      | isCrypt = (TBrickMoss, TBrickMoss, TPortal)
      | bStone b = (TAshlar, TAshlarWindow, TAshlarDoor)
      | otherwise = (TTimber, TTimberWindow, TTimberDoor)
    wall f = concat
      [ quad (tex i s) (Vtx xa lo za 0.01 63.99 l) (Vtx xb lo zb 63.99 63.99 l) (Vtx xb hi zb 63.99 0.01 l) (Vtx xa hi za 0.01 0.01 l)
      | i <- [0 .. n - 1], s <- [0 .. bStories b - 1]
      , let lo = y0 + storey * fromIntegral s, let hi = lo + storey
      , let (xa, za) = point i, let (xb, zb) = point (i + 1) ]
      where
        l = light f
        n = if f `elem` [North, South] then bNX b else bNZ b
        point i = let d = fromIntegral i * bay in case f of
          South -> (x0 + d, z0); North -> (x0 + d, z1)
          East -> (x1, z0 + d); West -> (x0, z0 + d)
        tex i s
          | f == bFacing b && s == 0 && i == n `div` 2 = doored
          | hash (230 + s + 4 * fromEnum' f) (round (bX b)) (round (bZ b) + i) < 0.62 = windowed
          | otherwise = plain
    fromEnum' f = case f of North -> 0; South -> 1; East -> 2; West -> 3 :: Int
    over = 0.55
    roofTex = if bStone b then TSlate else TShingle
    gable = if bStone b then TAshlar else TTimber
    tx = 64 / 3
    roof
      | alongX =
          let zm = bZ b; peak = top + halfZ b * 1.05; ex0 = x0 - over; ex1 = x1 + over
              eave = top - over * 1.05; run = (halfZ b + over) * 1.45 * tx; len = (ex1 - ex0) * tx
              slope z l = quad roofTex (Vtx ex0 eave z 0 run l) (Vtx ex1 eave z len run l) (Vtx ex1 peak zm len 0 l) (Vtx ex0 peak zm 0 0 l)
          in slope (z0 - over) 1 ++ slope (z1 + over) 0.6
             ++ [ Tri gable (Vtx x top z0 6 58 l) (Vtx x top z1 58 58 l) (Vtx x peak zm 32 8 l) | (x, l) <- [(x0, 0.66), (x1, 0.86)] ]
      | otherwise =
          let xm = bX b; peak = top + halfX b * 1.05; ez0 = z0 - over; ez1 = z1 + over
              eave = top - over * 1.05; run = (halfX b + over) * 1.45 * tx; len = (ez1 - ez0) * tx
              slope x l = quad roofTex (Vtx x eave ez0 0 run l) (Vtx x eave ez1 len run l) (Vtx xm peak ez1 len 0 l) (Vtx xm peak ez0 0 0 l)
          in slope (x1 + over) 0.92 ++ slope (x0 - over) 0.68
             ++ [ Tri gable (Vtx x0 top z 6 58 l) (Vtx x1 top z 58 58 l) (Vtx xm peak z 32 8 l) | (z, l) <- [(z0, 0.95), (z1, 0.56)] ]
    alongX = bNX b >= bNZ b

-- Plants and clutter ---------------------------------------------------------

plants :: [Prop]
plants =
  [ Prop s x (groundAt x z - 0.15) z w h
  | gz <- [0 .. 72], gx <- [0 .. 72 :: Int]
  , let x = (fromIntegral gx + hash 241 gx gz) * 7 + 2; z = (fromIntegral gz + hash 242 gx gz) * 7 + 2
  , hash 243 gx gz < 0.12 + 0.8 * noise 244 64 (x / 40) (z / 40) ^ (2 :: Int)
  , abs (x - 256) > 9 || z > 392
  , not (abs (x - 256) < 58 && z > 194 && z < 318)
  , not (or [ abs (x - sx) < 14 && abs (z - sz - 2) < 14 | Site sx sz _ _ <- sites ])
  , let k = 0.8 + 0.5 * hash 245 gx gz
  , let pick = hash 246 gx gz + 0.35 * (noise 247 64 (x / 90) (z / 90) - 0.5)
  , let (s, w, h) | pick < 0.4 = (SOak, 5 * k, 10 * k)
                  | pick < 0.62 = (SPine, 4.6 * k, 9.2 * k)
                  | pick < 0.74 = (SBirch, 4 * k, 8 * k)
                  | pick < 0.9 = (SBush, 2 * k, 2 * k)
                  | otherwise = (SBoulder, 2.2 * k, 2.2 * k) ]

clutter :: [Prop]
clutter =
  [ Prop SBarrel x (groundAt x z) z 1.3 1.3 | (x, z) <- [(265.2, 231), (246.5, 233), (246.3, 245.2), (265.6, 281), (281.5, 263.7)] ]
  ++ [ Prop (STorch 0) x (groundAt x z) z 1 2 | (x, z) <- [(250, 250), (262, 262), (250, 262), (262, 250)] ++ [ (sx + o, sz - 2) | Site sx sz _ _ <- sites, o <- [-3.5, 3.5] ] ]

-- | The solid part of a prop: the trunk of a tree, not its leaves. Radii and
-- heights are shares of the sprite's size, measured from the art.
obstacleOf :: Prop -> Maybe Obstacle
obstacleOf (Prop s x y z w h) = case s of
  SOak -> solid 0.08 0.5
  SPine -> solid 0.08 0.5
  SBirch -> solid 0.08 0.5
  SBoulder -> solid 0.4 0.5
  SBarrel -> solid 0.27 0.84
  STorch _ -> solid 0.16 0.64
  _ -> Nothing
  where solid r t = Just (Obstacle x z (r * w) (y + t * h))

-- | Obstacles are filed under every terrain cell within a metre of them.
obstaclesNear :: Float -> Float -> [Obstacle]
obstaclesNear x z = M.findWithDefault [] (ffloor (x / cellM), ffloor (z / cellM)) obstacleGrid

obstacleGrid :: M.Map (Int, Int) [Obstacle]
obstacleGrid = M.fromListWith (++)
  [ ((cx, cz), [o])
  | Just o <- map obstacleOf (plants ++ clutter)
  , let reach = obRadius o + 1; cells' a = [ffloor ((a - reach) / cellM) .. ffloor ((a + reach) / cellM)]
  , cx <- cells' (obX o), cz <- cells' (obZ o) ]
