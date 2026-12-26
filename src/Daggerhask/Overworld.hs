-- | The surface of the province: terrain, buildings, plants and the way they
-- are cut into tiles, over the plan in "Daggerhask.Province".
module Daggerhask.Overworld
  ( buildWilds, folkOf, arrival
  , Building (..), Facing (..), Bay (..), buildings, buildingsNear, bayAt, storey, doorOf, halfX, halfZ
  ) where

import Prelude hiding (sin)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V

import Daggerhask.Noise
import Daggerhask.Palette
import Daggerhask.Province
import Daggerhask.Sprites
import Daggerhask.Texture (Tex (..))
import Daggerhask.Trig (sin)
import Daggerhask.World

data Facing = North | South | East | West deriving (Eq)

data Building = Building
  { bX, bZ :: !Float      -- ^ centre
  , bNX, bNZ :: !Int      -- ^ size in 3 m bays
  , bStories :: !Int
  , bFacing :: !Facing
  , bStone, bThatch :: !Bool
  , bUse :: !Service
  , bName :: String
  }

bay :: Float
bay = 3

-- | A plot beside a street: offset from the middle, size and front.
type Plot = (Float, Float, Int, Int, Facing)

buildingsOf :: Town -> [Building]
buildingsOf t
  | tnId t == 0 = zipWith harrowmere [0 ..] (alongMain [48, 33, 18] ++ alongCross)
  | otherwise = zipWith dress [0 ..] plots
  where
    k = tnKind t
    place (dx, dz, nx, nz, front) = Building (tnX t + dx) (tnZ t + dz) nx nz (storeys (tnX t + dx) (tnZ t + dz)) front
    storeys x z = if k == Hamlet then 1 else 1 + hashI (if k == City then 3 else 2) 751 (round x) (round z)
    size salt x z = 3 + hashI 2 salt (round (tnX t + x)) (round (tnZ t + z))
    alongMain zs = [ (s * 14, z, 3, 3 + hashI 2 5 (round (tnZ t + z)) (round s), if s > 0 then West else East) | z <- map negate zs ++ reverse zs, s <- [-1, 1] ] :: [Plot]
    alongCross = [ (x, s * 14, 3 + hashI 2 6 (round (tnX t + x)) (round s), 3, if s > 0 then South else North) | x <- [-48, -32, 32, 48], s <- [-1, 1] ] :: [Plot]
    lane x zs = [ (x + s * 14, z, 3, size 752 (x + s * 14) z, if s > 0 then West else East) | z <- map negate zs ++ zs, s <- [-1, 1] ] :: [Plot]

    harrowmere i p@(dx, dz, _, _, _) =
      let (use, name, stone) = case i :: Int of
            4 -> (Tavern, tnTavern t, False)
            5 -> (Store, tnStore t, False)
            7 -> (Temple, tnTemple t, True)
            _ -> (House, lockedHouse, hash 7 i 0 > 0.65)
      in (place (dx, dz, w p, d p, f p) stone False use name) { bStories = 1 + hashI 2 8 i 0 }
    w (_, _, a, _, _) = a; d (_, _, _, a, _) = a; f (_, _, _, _, a) = a

    allPlots = case k of
      Hamlet -> lane 0 [18, 33]
      Village -> lane 0 [18, 33, 48] ++ alongCross
      Market -> concat [ lane x [18, 33, 48, 63] | x <- [0, -44, 44] ]
      City -> concat [ lane x [18, 33, 48, 63, 78, 93] | x <- [0, -44, 44, -88, 88] ]
    -- The services stand on the main street near the middle; elsewhere a
    -- few plots are empty.
    central (dx, dz, _, _, _) = abs dx < 15 && abs dz < 34
    services = take (if k == Hamlet then 1 else if hasEnchanter t then 4 else 3) (sortOn (\(i, _) -> hash 753 i (tnId t)) [ q | q@(_, p) <- zip [0 :: Int ..] allPlots, central p ])
    plots = [ (p, lookup i (zip (map fst services) [Tavern, Store, Temple, Enchanter])) | (i, p) <- zip [0 ..] allPlots
            , lookup i services /= Nothing || hash 754 i (tnId t) > (if k <= Village then 0.2 else 0.07) ]
    -- Highland folk build in stone, and poorer ones roof with thatch.
    stony = case landAt (tnX t) (tnZ t) of Highland -> 0.75; Heath -> 0.45; Fen -> 0.05; _ -> if k == City then 0.4 else 0.2
    thatched = case k of Hamlet -> 0.8; Village -> 0.45; Market -> 0.15; City -> 0
    dress i (p, use) = case use of
      Just Tavern -> (place p False False Tavern (tnTavern t)) { bStories = 2 }
      Just Store -> place p (hash 755 i (tnId t) < stony) False Store (tnStore t)
      Just Temple -> place p True False Temple (tnTemple t)
      Just Enchanter -> place p True False Enchanter (tnEnchanter t)
      _ -> place p (hash 755 i (tnId t) < stony) (hash 756 (i :: Int) (tnId t) < thatched) House lockedHouse
    lockedHouse = "a locked house"

cryptHouses :: [Building]
cryptHouses = [ Building (stX s) (stZ s + 4) 3 2 1 South True False (EnterCrypt i) (stName s) | (i, s) <- zip [0 ..] sites ]

halfX, halfZ :: Building -> Float
halfX b = fromIntegral (bNX b) * bay / 2
halfZ b = fromIntegral (bNZ b) * bay / 2

buildings :: [Building]
buildings = cryptHouses ++ concatMap buildingsOf towns

-- | Buildings by every tile that they, or a few metres around them, touch.
buildingGrid :: M.Map (Int, Int) [Building]
buildingGrid = M.fromListWith (flip (++))
  [ ((i, j), [b]) | b <- buildings
  , i <- [tileOf (bX b - halfX b - 5) .. tileOf (bX b + halfX b + 5)], j <- [tileOf (bZ b - halfZ b - 5) .. tileOf (bZ b + halfZ b + 5)] ]

buildingsNear :: Float -> Float -> [Building]
buildingsNear x z = M.findWithDefault [] (tileOf x, tileOf z) buildingGrid

inBuilding :: Float -> Float -> Bool
inBuilding x z = any (\b -> abs (x - bX b) < halfX b && abs (z - bZ b) < halfZ b) (buildingsNear x z)

buildWilds :: Level
buildWilds = Level
  { lvArea = Wilds
  , lvChunksNear = \x z r -> [ c | (i, j) <- tilesNear (r + 16) x z, c <- chunkTile i j ]
  , lvFloor = \x _ z -> groundAt x z
  , lvCeil = \_ _ _ -> 1e6
  , lvFloors = \x z -> [groundAt x z]
  , lvSolid = \x _ z -> solid x z
  , lvDeep = \x z -> groundAt x z < waterLevel - 0.8
  , lvPropsNear = \x z r -> [ p | (i, j) <- tilesNear r x z, p <- propTile i j ]
  , lvObstacles = obstaclesNear
  , lvPortals = map portalOf buildings ++ posts
  , lvPortalsNear = \x z -> map portalOf (buildingsNear x z) ++ M.findWithDefault [] (tileOf x, tileOf z) postGrid
  , lvDoors = V.empty
  , lvLevers = []
  , lvTraps = V.empty
  , lvWater = const Nothing
  , lvHidden = const Nothing
  , lvSpawns = [ (l, stand x z) | (l, x, z) <- folkOf home ]
  , lvLoot = [(LootGold 15, stand 296 262), (LootPotion, stand 250 371)]
  , lvStart = let (x, z, yaw) = arrival home in (stand x z, yaw)
  , lvCell = cellM
  , lvStoreys = 1
  , lvStorey = const 0
  , lvMapCell = const mapCell
  , lvLead = id
  , lvWay = \_ _ to -> to
  }
  where
    stand x z = (x, groundAt x z, z)
    posts = [ Portal (sgX s) (groundAt (sgX s) (sgZ s)) (sgZ s) (Signpost i) "Signpost" | (i, s) <- zip [0 ..] signs ]
    postGrid = M.fromListWith (++) [ ((i, j), [q]) | q <- posts, i <- [tileOf (ptX q - 5) .. tileOf (ptX q + 5)], j <- [tileOf (ptZ q - 5) .. tileOf (ptZ q + 5)] ]
    solid x z = abs (x - 256) > provinceHalf - 12 || abs (z - 256) > provinceHalf - 12 || inBuilding x z
    portalOf b = let (x, z) = doorOf b in Portal x (groundAt x z) z (bUse b) (bName b)
    mapCell cx cz
      | abs (x - 256) > provinceHalf || abs (z - 256) > provinceHalf = 0
      | inBuilding x z = col Red 9
      | groundAt x z < waterLevel = col Blue 7
      | otherwise = case groundTex cx cz of
          TCobble -> col Stone 11
          TDirt -> col Tan 8
          TRock -> col Stone 7
          TSnow -> col Sky 13
          THeath -> col Violet (4 + lie)
          TMarsh -> col Olive (4 + lie)
          _ -> col Leaf (4 + lie)
      where
        x = (fromIntegral cx + 0.5) * cellM; z = (fromIntegral cz + 0.5) * cellM
        lie = max (-2) (min 6 ((groundAt x z - elevation x z) * 0.25))

-- | Tiles that come within a distance of a point.
tilesNear :: Float -> Float -> Float -> [(Int, Int)]
tilesNear r x z = [ (i, j) | j <- [tileOf (z - r) .. tileOf (z + r)], i <- [tileOf (x - r) .. tileOf (x + r)] ]

-- | Who is about in a settlement, and in Harrowmere's case what lurks nearby.
folkOf :: Town -> [(Look, Float, Float)]
folkOf t
  | tnId t == 0 = (LElder, 259, 252) : [ (LVillager i, 256 + 3 * sin (fromIntegral i * 2), 216 + fromIntegral i * 13) | i <- [0 .. 5] ]
      ++ [ (LRat, 256 + dx, 340 + dz) | (dx, dz) <- [(-8, 0), (9, 8), (2, 18)] ] ++ [(LSkeleton, 262, 366)]
  | otherwise = [ (LVillager (hashI 6 761 i (tnId t)), tnX t + lane i + 3 * sin (fromIntegral i * 2), tnZ t + reach * (2 * (fromIntegral i + 0.5) / fromIntegral n - 1)) | i <- [0 .. n - 1] ]
  where
    n = case tnKind t of Hamlet -> 4; Village -> 6; Market -> 11; City -> 18 :: Int
    reach = snd (halfExtent (tnKind t)) - 8
    lane i = case tnKind t of Market -> [0, -44, 44] !! (i `mod` 3); City -> [0, -44, 44, -88, 88] !! (i `mod` 5); _ -> 0

-- | Where a traveller comes into a settlement: position and heading.
arrival :: Town -> (Float, Float, Float)
arrival t = (tnX t, tnZ t - snd (halfExtent (tnKind t)) - 2, 0)

-- Terrain -------------------------------------------------------------------

groundTex :: Int -> Int -> Tex
groundTex cx cz
  | inTown && onStreet (tnKind t) dx dz = if tnKind t == Hamlet then TDirt else TCobble
  | roadDist x z < 4 && not inTown = TDirt
  | or [ abs (x - bX b) < 5 && z < bZ b - 3 && z > bZ b - 12 | b <- buildingsNear x z, isCrypt b ] = TDirt
  | inTown && hash 211 cx cz < 0.3 = TDirt
  | land == Highland && middle - snowLine + 14 * (hash 213 cx cz - 0.5) > 0 = TSnow
  | slope > (if land == Highland then 2 else 2.4) = TRock
  | otherwise = case land of
      Highland | patch > 0.55 -> THeath
      Heath | patch > 0.36 -> THeath
      Fen -> TMarsh
      _ | patch > 0.5 -> TMeadow
        | otherwise -> TGrass
  where
    x = (fromIntegral cx + 0.5) * cellM; z = (fromIntegral cz + 0.5) * cellM
    (t, _) = townNear x z
    (dx, dz) = (x - tnX t, z - tnZ t)
    inTown = let (hx, hz) = halfExtent (tnKind t) in abs dx < hx && abs dz < hz
    land = landAt x z
    patch = noise 212 4096 (x / 24) (z / 24)
    hs = [heightIx cx cz, heightIx (cx + 1) cz, heightIx (cx + 1) (cz + 1), heightIx cx (cz + 1)]
    slope = maximum hs - minimum hs
    middle = sum hs / 4

-- | The ground, water and buildings of a tile.
chunkTile :: Int -> Int -> [Chunk]
chunkTile = inTiles [] $ \tx tz -> [mkChunk (concat [ cell (tx * n + i) (tz * n + j) | j <- [0 .. n - 1], i <- [0 .. n - 1] ]
                                          ++ concat [ buildingTris b | b <- M.findWithDefault [] (tx, tz) buildingGrid, (tileOf (bX b), tileOf (bZ b)) == (tx, tz) ])]
  where
    n = round (tileM / cellM)
    cell cx cz = Tri t a b c : Tri t a c d : water
      where
        t = groundTex cx cz
        a = v 0 0; b = v 1 0; c = v 1 1; d = v 0 1
        v i j = Vtx (fromIntegral (cx + i) * cellM) (heightIx (cx + i) (cz + j)) (fromIntegral (cz + j) * cellM)
                    (fromIntegral i * 64) (fromIntegral j * 64) (sun (cx + i) (cz + j))
        water | minimum [ heightIx (cx + i) (cz + j) | i <- [0, 1], j <- [0, 1] ] >= waterLevel = []
              | otherwise = quad TWater (w 0 0) (w 1 0) (w 1 1) (w 0 1)
        w i j = Vtx (fromIntegral (cx + i) * cellM) waterLevel (fromIntegral (cz + j) * cellM) (fromIntegral i * 64) (fromIntegral j * 64) 0.95
    -- Sunlight from the south-east on the smoothed slope.
    sun x z =
      let dx = heightIx (x + 1) z - heightIx (x - 1) z
          dz = heightIx x (z + 1) - heightIx x (z - 1)
          ny = 2 * cellM
      in max 0.35 (min 1 (0.22 + 0.78 * (-0.5 * dx + 0.45 * dz + 0.95 * ny) / sqrt (dx * dx + dz * dz + ny * ny)))

isCrypt :: Building -> Bool
isCrypt b = case bUse b of EnterCrypt _ -> True; _ -> False

-- Buildings -----------------------------------------------------------------

doorOf :: Building -> (Float, Float)
doorOf b = case bFacing b of
  South -> (bX b + off (bNX b), bZ b - halfZ b)
  North -> (bX b + off (bNX b), bZ b + halfZ b)
  East  -> (bX b + halfX b, bZ b + off (bNZ b))
  West  -> (bX b - halfX b, bZ b + off (bNZ b))
  where off n = (fromIntegral (n `div` 2) + 0.5 - fromIntegral n / 2) * bay

-- | Height of a storey.
storey :: Float
storey = 3.2

data Bay = Plain | Windowed | Doored

-- | What is in a bay of a wall, on some storey. The same from both sides.
bayAt :: Building -> Facing -> Int -> Int -> Bay
bayAt b f i s
  | f == bFacing b && s == 0 && i == n `div` 2 = Doored
  | hash (230 + s + 4 * side) (round (bX b)) (round (bZ b) + i) < 0.62 = Windowed
  | otherwise = Plain
  where
    n = if f `elem` [North, South] then bNX b else bNZ b
    side = case f of North -> 0; South -> 1; East -> 2; West -> 3 :: Int

buildingTris :: Building -> [Tri]
buildingTris b = concat [wall f | f <- [North, South, East, West]] ++ roof
  where
    x0 = bX b - halfX b; x1 = bX b + halfX b
    z0 = bZ b - halfZ b; z1 = bZ b + halfZ b
    (doorX, doorZ) = doorOf b
    y0 = if isCrypt b then groundAt doorX (doorZ - 0.5) else minimum [ groundAt x z | x <- [x0, x1], z <- [z0, z1] ]
    top = y0 + storey * fromIntegral (bStories b)
    light f = case f of South -> 0.95; East -> 0.86; West -> 0.66; North -> 0.56
    (plain, windowed, doored)
      | isCrypt b = (TBrickMoss, TBrickMoss, TPortal)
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
        tex i s = case bayAt b f i s of Doored -> doored; Windowed -> windowed; Plain -> plain
    over = 0.55
    roofTex | bStone b = TSlate | bThatch b = TThatch | otherwise = TShingle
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

-- | Everything standing in a tile.
propTile :: Int -> Int -> [Prop]
propTile = inTiles [] (\tx tz -> plants tx tz ++ M.findWithDefault [] (tx, tz) clutterGrid)

-- | At most one plant for each 7 m of a loose lattice, by the kind of country.
plants :: Int -> Int -> [Prop]
plants tx tz =
  [ Prop s x (groundAt x z - 0.15) z w h
  | gz <- lattice tz, gx <- lattice tx
  , let x = (fromIntegral gx + hash 241 gx gz) * 7 + 2; z = (fromIntegral gz + hash 242 gx gz) * 7 + 2
  , tileOf x == tx, tileOf z == tz, abs (x - 256) < provinceHalf - 8, abs (z - 256) < provinceHalf - 8
  , let land = landAt x z
  , hash 243 gx gz < density land * (0.12 + 0.8 * noise 244 4096 (x / 40) (z / 40) ^ (2 :: Int))
  , roadDist x z > 9
  , let (t, _) = townNear x z; (hx, hz) = halfExtent (tnKind t)
  , not (abs (x - tnX t) < hx - 2 && abs (z - tnZ t) < hz + 4)
  , null [ () | b <- cryptsNear tx tz, abs (x - bX b) < 14 && abs (z - bZ b + 2) < 14 ]
  , let k = 0.8 + 0.5 * hash 245 gx gz
        pick = hash 246 gx gz + 0.35 * (noise 247 4096 (x / 90) (z / 90) - 0.5)
        ground = groundAt x z
        (s, w, h) = growth land pick k
  , ground > waterLevel + 0.2 || s == SReeds && ground > waterLevel - 0.8, s == SBoulder || s == SReeds || ground < 58 ]
  where
    lattice t = [ffloor ((fromIntegral t * tileM - 2) / 7) - 1 .. ffloor ((fromIntegral (t + 1) * tileM - 2) / 7)]
    density l = case l of Vale -> 1; Woods -> 1.9; Heath -> 0.7; Fen -> 1.3; Highland -> 0.8 :: Float

-- | What grows in some country, given a throw from about 0 to 1.
growth :: Land -> Float -> Float -> (Sprite, Float, Float)
growth land pick k = case land of
  Woods | pick < 0.5 -> oak
        | pick < 0.72 -> birch
        | pick < 0.95 -> bush
        | otherwise -> boulder
  Heath | pick < 0.6 -> (SHeather, 1.3 * k, 1.1 * k)
        | pick < 0.72 -> birch
        | pick < 0.86 -> bush
        | otherwise -> boulder
  Fen | pick < 0.68 -> (SReeds, 1.4 * k, 1.4 * k)
      | pick < 0.84 -> (SDeadTree, 4 * k, 8 * k)
      | otherwise -> bush
  Highland | pick < 0.55 -> pine
           | pick < 0.65 -> (SHeather, 1.3 * k, 1.1 * k)
           | otherwise -> boulder
  Vale | pick < 0.4 -> oak
       | pick < 0.62 -> pine
       | pick < 0.74 -> birch
       | pick < 0.9 -> bush
       | otherwise -> boulder
  where
    oak = (SOak, 5 * k, 10 * k); pine = (SPine, 4.6 * k, 9.2 * k); birch = (SBirch, 4 * k, 8 * k)
    bush = (SBush, 2 * k, 2 * k); boulder = (SBoulder, 2.2 * k, 2.2 * k)

cryptsNear :: Int -> Int -> [Building]
cryptsNear tx tz = [ b | j <- [-1 .. 1], i <- [-1 .. 1], b <- M.findWithDefault [] (tx + i, tz + j) buildingGrid, isCrypt b ]

clutterGrid :: M.Map (Int, Int) [Prop]
clutterGrid = M.fromListWith (++) [ ((tileOf (pX p), tileOf (pZ p)), [p]) | p <- clutter ]

clutter :: [Prop]
clutter =
  [ Prop SBarrel x (groundAt x z) z 1.3 1.3 | (x, z) <- [(265.2, 231), (246.5, 233), (246.3, 245.2), (265.6, 281), (281.5, 263.7)] ++ concatMap barrels (drop 1 towns) ]
  ++ [ Prop SSign (sgX s) (groundAt (sgX s) (sgZ s)) (sgZ s) 2 2 | s <- signs ]
  ++ [ Prop (STorch 0) x (groundAt x z) z 1 2 | (x, z) <- [ (tnX t + i, tnZ t + j) | t <- towns, i <- [-6, 6], j <- [-6, 6] ] ++ [ (stX s + o, stZ s - 2) | s <- sites, o <- [-3.5, 3.5] ] ]
  where
    -- At a front corner of some houses, on the side away from the door.
    barrels t = [ if bFacing b == West then (bX b - halfX b - 0.7, bZ b - halfZ b + 0.7) else (bX b + halfX b + 0.7, bZ b - halfZ b + 0.7)
                | (i, b) <- zip [0 ..] (buildingsOf t), bFacing b `elem` [East, West], hash 262 i (tnId t) < 0.2 ]

-- | The solid part of a prop: the trunk of a tree, not its leaves. Radii and
-- heights are shares of the sprite's size, measured from the art.
obstacleOf :: Prop -> Maybe Obstacle
obstacleOf (Prop s x y z w h) = case s of
  SOak -> solid 0.08 0.5
  SPine -> solid 0.08 0.5
  SBirch -> solid 0.08 0.5
  SDeadTree -> solid 0.08 0.5
  SBoulder -> solid 0.4 0.5
  SBarrel -> solid 0.27 0.84
  STorch _ -> solid 0.16 0.64
  _ -> Nothing
  where solid r t = Just (Obstacle x z (r * w) (y + t * h))

-- | Obstacles are filed under every terrain cell within a metre of them.
obstaclesNear :: Float -> Float -> [Obstacle]
obstaclesNear x z = M.findWithDefault [] (ffloor (x / cellM), ffloor (z / cellM)) (obstacleTile (tileOf x) (tileOf z))

obstacleTile :: Int -> Int -> M.Map (Int, Int) [Obstacle]
obstacleTile = inTiles M.empty $ \tx tz -> M.fromListWith (++)
  [ ((cx, cz), [o])
  | j <- [-1 .. 1], i <- [-1 .. 1], Just o <- map obstacleOf (propTile (tx + i) (tz + j))
  , let reach = obRadius o + 1; cells' a = [ffloor ((a - reach) / cellM) .. ffloor ((a + reach) / cellM)]
  , cx <- cells' (obX o), cz <- cells' (obZ o), cx `div` perTile == tx, cz `div` perTile == tz ]
  where perTile = round (tileM / cellM)
