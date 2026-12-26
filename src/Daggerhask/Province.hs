-- | The lie of the land: where the province's settlements, roads and crypts
-- are, and the height and character of the ground at any point. The province is
-- the same in every game, and is worked out piece by piece as it is needed.
module Daggerhask.Province
  ( Town (..), hasEnchanter, Kind (..), kindName, towns, home, townAt, townNear, halfExtent, townRadius
  , Site (..), sites, siteAt, bearingName
  , Road (..), roads, roadDist, Seg (..), Sign (..), signs
  , Land (..), landAt, waterLevel, snowLine, groundAt, heightIx, cellM, tileM
  , provinceHalf, centre, inTiles, tileOf, onStreet, elevation
  ) where

import Prelude hiding (atan2, cos, sin)
import Data.List (minimumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import Daggerhask.Noise
import Daggerhask.Trig (atan2, cos, sin)

-- Extent --------------------------------------------------------------------

-- | Side of a terrain cell, and of the tiles that ground is built in.
cellM, tileM :: Float
cellM = 4
tileM = 32

-- | Harrowmere is in the middle of the province.
centre :: (Float, Float)
centre = (256, 256)

-- | Distance from the middle to each edge.
provinceHalf :: Float
provinceHalf = 4096

-- | Tiles are numbered from the origin, so some are negative.
tileOf :: Float -> Int
tileOf a = ffloor (a / tileM)

firstTile, tilesAcross, cellsPerTile :: Int
firstTile = tileOf (256 - provinceHalf)
tilesAcross = round (2 * provinceHalf / tileM)
cellsPerTile = round (tileM / cellM)

-- | Remember something for every tile. Each is worked out when first wanted.
inTiles :: a -> (Int -> Int -> a) -> Int -> Int -> a
inTiles outside f = \x z ->
  let i = x - firstTile; j = z - firstTile
  in if i < 0 || j < 0 || i >= tilesAcross || j >= tilesAcross then outside else V.unsafeIndex table (j * tilesAcross + i)
  where table = V.generate (tilesAcross * tilesAcross) (\k -> let (j, i) = k `quotRem` tilesAcross in f (i + firstTile) (j + firstTile))

-- Settlements ----------------------------------------------------------------

data Kind = Hamlet | Village | Market | City deriving (Eq, Ord, Show, Enum, Bounded)

kindName :: Kind -> String
kindName k = case k of Hamlet -> "hamlet"; Village -> "village"; Market -> "market town"; City -> "city"

data Town = Town
  { tnId :: !Int          -- ^ index into 'towns'
  , tnX, tnZ :: !Float
  , tnKind :: !Kind
  , tnName, tnTavern, tnStore, tnTemple :: String
  , tnEnchanter :: String  -- ^ see 'hasEnchanter'
  }

-- | Harrowmere, where every game begins.
home :: Town
home = Town 0 256 256 Village "Harrowmere" "The Drowned Lantern" "Oswin's Provisions" "Chapel of the Quiet Flame" ""

townAt :: Int -> Town
townAt i = townsV V.! max 0 (min (V.length townsV - 1) i)

townsV :: V.Vector Town
townsV = V.fromList towns

-- | Harrowmere, then the rest, scattered over a loose lattice around it.
towns :: [Town]
towns = home : zipWith name [1 ..] places
  where
    slots = 7 :: Int
    spacing = 1080
    places = [ (x, z) | j <- [0 .. slots - 1], i <- [0 .. slots - 1], (i, j) /= (3, 3), hash 701 i j > 0.24 || abs (i - 3) + abs (j - 3) == 1
             , let at k n = fromIntegral (round ((256 + (fromIntegral (n - 3) + 0.56 * (hash k i j - 0.5)) * spacing) / 4) * 4 :: Int) :: Float
             , let x = at 702 i, let z = at 703 j ]
    -- The biggest places are ranked by a throw of the dice.
    ranks = M.fromList (zip (sortOn (\i -> hash 704 i 0) [1 .. length places]) [0 :: Int ..])
    kindOf i = case M.findWithDefault 99 i ranks of
      0 -> City
      r | r < 7 -> Market
        | r < 19 -> Village
        | otherwise -> Hamlet
    shuffled k xs = map snd (sortOn fst [ (hash k n 0, x) | (n, x) <- zip [0 ..] xs ])
    pick k i xs = xs !! hashI (length xs) k i 0
    name i (x, z) = Town i x z (kindOf i) (townNames !! (i - 1)) (tavernNames !! (i - 1))
      (keepers !! ((i - 1) `mod` length keepers) ++ "'s " ++ pick 711 i ["Provisions", "Arms", "Sundries", "Outfitting", "Goods"])
      (pick 712 i ["Chapel of the ", "Shrine of the ", "Chapel of the ", "House of the "] ++ pick 713 i ["Quiet Flame", "Open Hand", "Last Light", "Patient Dead", "Hidden Spring", "Long Dawn"])
      (keepers !! ((i + 10) `mod` length keepers) ++ "'s " ++ pick 718 i ["Charms", "Sigils", "Wards"])
    townNames = zipWith (\n p -> joined p (pick 714 n endings)) [0 ..]
      (shuffled 715 [ "Alder", "Bram", "Cold", "Dun", "Elm", "Fallow", "Gal", "Hart", "Iver", "Kes", "Lang", "Mal", "Nether", "Oak", "Pen", "Quarn", "Raven", "Stan", "Thorn", "Under"
                    , "Wester", "Yar", "Ash", "Brack", "Crow", "Dray", "Ember", "Frost", "Grey", "Holl", "Kings", "Low", "Mill", "Nor", "Over", "Red", "Swan", "Tarn", "Win", "Bar", "Carr", "Den", "Ever", "Gors", "Hazel", "Lin", "Moss", "Stone" ])
    endings = ["wick", "ford", "by", "ham", "stead", "mere", "holt", "combe", "ton", "ley", "den", "worth", "gate", "bridge"]
    joined p e = if last p == head' e then p ++ drop 1 e else p ++ e
    head' = foldr const ' '
    tavernNames = shuffled 716 [ "The " ++ a ++ " " ++ n | (k, a) <- zip [0 :: Int ..] ["Crooked", "Gilded", "Sleeping", "Black", "Laughing", "Blind", "Silver", "Merry", "Broken", "Hanged", "Red", "Weary"]
                               , (j, n) <- zip [0 ..] ["Stag", "Kettle", "Pilgrim", "Crow", "Ox", "Anchor", "Bishop", "Hound", "Wheel", "Candle", "Mare", "Tankard"], (k + j) `mod` 3 == 0 ]
    keepers = shuffled 717 ["Aldith", "Bertram", "Cuthwin", "Dorrit", "Edric", "Frida", "Godwin", "Hild", "Isolde", "Jocelyn", "Kenelm", "Leofric", "Mildred", "Norbert", "Odile", "Percival", "Rosamund", "Sigrid", "Thurstan", "Ursula", "Wilfred", "Winifred"]

-- | Only the larger places have an enchanter.
hasEnchanter :: Town -> Bool
hasEnchanter t = tnKind t >= Market

-- | The nearest settlement and how far away its middle is.
townNear :: Float -> Float -> (Town, Float)
townNear x z = let (d, i) = V.minimum (V.imap (\k t -> (away x z (tnX t) (tnZ t), k)) townsV) in (townAt i, sqrt d)
  where away a b c d = (a - c) * (a - c) + (b - d) * (b - d)

-- | How far streets run from the middle, along x and along z.
halfExtent :: Kind -> (Float, Float)
halfExtent k = case k of Hamlet -> (30, 45); Village -> (60, 58); Market -> (66, 72); City -> (110, 104)

-- | Level ground reaches this far, and wild beasts keep a little further off.
townRadius :: Kind -> Float
townRadius k = case k of Hamlet -> 54; Village -> 64; Market -> 98; City -> 151

-- | Is an offset from a settlement's middle in one of its streets?
onStreet :: Kind -> Float -> Float -> Bool
onStreet k dx dz = abs dx < hx && abs dz < hz && (abs dz < w || any (\s -> abs (dx - s) < w) lanes)
  where
    (hx, hz) = halfExtent k
    w = if k == Hamlet then 4 else 6
    lanes = case k of Market -> [-44, 0, 44]; City -> [-88, -44, 0, 44, 88]; _ -> [0]

-- Roads ---------------------------------------------------------------------

data Seg = Seg !Float !Float !Float !Float

-- | Joins two settlements by index, as points along the way.
data Road = Road { rdFrom, rdTo :: !Int, rdPath :: [(Float, Float)] }

-- | A road joins two places unless some third is nearer to both of them, which
-- is enough to connect everywhere.
roads :: [Road]
roads = [ Road (tnId a) (tnId b) (path a b) | a <- towns, b <- drop (tnId a + 1) towns, let d = apart a b, not (any (\c -> max (apart a c) (apart b c) < d) towns) ]
  where
    apart a b = sqrt ((tnX a - tnX b) ^ (2 :: Int) + (tnZ a - tnZ b) ^ (2 :: Int))
    path a b =
      let (ex, ez, ax, az) = gateway a b; (fx, fz, bx, bz) = gateway b a
          out t = if tnId t == 0 then 140 else 36
          p0@(x0, z0) = (ex + ax * out a, ez + az * out a); p3@(x3, z3) = (fx + bx * out b, fz + bz * out b)
          len = sqrt ((x3 - x0) ^ (2 :: Int) + (z3 - z0) ^ (2 :: Int))
          (x1, z1) = (x0 + ax * len * 0.3, z0 + az * len * 0.3); (x2, z2) = (x3 + bx * len * 0.3, z3 + bz * len * 0.3)
          n = max 4 (ceiling (len / 24)) :: Int
          curve i =
            let t = fromIntegral i / fromIntegral n; s = 1 - t
                bez p q r w = s * s * s * p + 3 * s * s * t * q + 3 * s * t * t * r + t * t * t * w
                sway k = 90 * sin (pi * t) * (noise k 4096 (t * len / 170 + 9 * fromIntegral (tnId a)) (fromIntegral (tnId b)) - 0.5)
            in (bez x0 x1 x2 x3 + sway 721, bez z0 z1 z2 z3 + sway 722)
      in [(tnX a, tnZ a), (ex, ez), p0] ++ map curve [1 .. n - 1] ++ [p3, (fx, fz), (tnX b, tnZ b)]
    -- Where the street towards another place ends, and which way it points.
    gateway a b =
      let (hx, hz) = halfExtent (tnKind a)
          (dx, dz) = (tnX b - tnX a, tnZ b - tnZ a)
          -- North of Harrowmere there is only the crypt.
          ways = [ (ux, uz) | (ux, uz) <- [(1, 0), (-1, 0), (0, 1), (0, -1)], not (tnId a == 0 && uz > 0) ]
          (ux', uz') = minimumBy (comparing (\(ux, uz) -> -(ux * dx + uz * dz))) ways
      in (tnX a + ux' * hx, tnZ a + uz' * hz, ux', uz')

-- | A post where roads leave a settlement: position and where they lead.
data Sign = Sign { sgX, sgZ :: !Float, sgTown :: !Int, sgLeads :: [Int] }

signs :: [Sign]
signs = [ Sign (gx + 1.5 * ux + 5.5 * uz) (gz + 1.5 * uz - 5.5 * ux) i leads
        | ((i, gx, gz), leads) <- M.toList ends, let t = townAt i; ux = signum (gx - tnX t); uz = signum (gz - tnZ t) ]
  where
    ends = M.fromListWith (flip (++)) (concat [ [(end (rdFrom r) (rdPath r), [rdTo r]), (end (rdTo r) (reverse (rdPath r)), [rdFrom r])] | r <- roads ])
    end i p = case p of (_ : (x, z) : _) -> (i, x, z); _ -> (i, 0, 0)

segments :: [Seg]
segments = Seg 256 256 256 372 : Seg 256 256 256 44 : concat [ zipWith (\(a, b) (c, d) -> Seg a b c d) p (drop 1 p) | Road _ _ p <- roads ]

-- | Distance to the middle of the nearest road, if it is less than 32 m.
roadDist :: Float -> Float -> Float
roadDist x z = foldr (min . dist) 32 (M.findWithDefault [] (ffloor (x / 64), ffloor (z / 64)) roadGrid)
  where
    dist (Seg a b c d) =
      let ux = c - a; uz = d - b
          t = max 0 (min 1 (((x - a) * ux + (z - b) * uz) / max 1e-3 (ux * ux + uz * uz)))
      in sqrt ((x - a - ux * t) ^ (2 :: Int) + (z - b - uz * t) ^ (2 :: Int))

roadGrid :: M.Map (Int, Int) [Seg]
roadGrid = M.fromListWith (++)
  [ ((i, j), [s]) | s@(Seg a b c d) <- segments
  , i <- [ffloor ((min a c - 32) / 64) .. ffloor ((max a c + 32) / 64)], j <- [ffloor ((min b d - 32) / 64) .. ffloor ((max b d + 32) / 64)] ]

-- Crypts --------------------------------------------------------------------

-- | A crypt entrance: position, name, the settlement whose folk speak of it,
-- and its direction from there.
data Site = Site { stX, stZ :: !Float, stName, stWhere :: String, stTown :: !Int }

siteAt :: Int -> Site
siteAt i = sitesV V.! max 0 (min (V.length sitesV - 1) i)

sitesV :: V.Vector Site
sitesV = V.fromList sites

-- | The story's crypt comes first, then Harrowmere's others.
sites :: [Site]
sites =
  [ Site 256 376 "Crypt of Veldrane" "to the north" 0
  , Site 404 296 "The Sunken Barrow" "to the east" 0
  , Site 108 228 "Saint Orrin's Hollow" "to the west" 0
  , Site 336 108 "The Drover's Tomb" "to the south-east" 0 ]
  ++ zipWith (\n (t, (x, z)) -> Site x z n (bearingName (x - tnX t) (z - tnZ t)) (tnId t)) names (concatMap around (drop 1 towns))
  where
    around t = map ((,) t) (take (2 + hashI 2 731 (tnId t) 0) (spread [] ([ p | k <- [0 .. 240], Just p <- [candidate t k] ] ++ mounds t)))
    spread kept (p : ps) | all (\q -> gap p q > 95) kept = p : spread (p : kept) ps
                         | otherwise = spread kept ps
    spread _ [] = []
    gap (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d)) :: Float
    -- Open, dry ground, off the road and out of sight of the houses. The
    -- search widens until it finds some, or else settles for a mound beside
    -- a causeway, joined to it by the level ground around every crypt.
    candidate t k =
      let a = 2 * pi * hash 732 (tnId t) k; r = townRadius (tnKind t) + 80 + (200 + 2 * fromIntegral (min 120 k)) * hash 733 (tnId t) k
          x = tnX t + r * sin a; z = tnZ t + r * cos a
          (near, d) = townNear x z
          dry = and [ rough (x + i) (z + j) > waterLevel + 1.5 | i <- [-16, 0, 16], j <- [-20, 0, 16] ]
          -- Someone can walk straight there, or straight to a road.
          shallow p q = rough p q > waterLevel - 0.5
          way = and [ shallow (x + (tnX t - x) * i / 60) (z + (tnZ t - z) * i / 60) | i <- [1 .. 60] ] || or [ toRoad (pi / 6 * i) | i <- [0 .. 11] ]
          toRoad b = any (\(p, q) -> roadDist p q < 5) (takeWhile (uncurry shallow) [ (x + s * sin b, z + s * cos b) | s <- [4, 8 .. 120] ])
          level = maximum hs - minimum hs < 9 where hs = [ rough (x + i) (z + j) | i <- [-16, 16], j <- [-20, 16] ]
          clear = and [ roadDist (x + i) (z + j) > 24 | i <- [-12, 0, 12], j <- [-12, 0, 12] ]
          inside = abs (x - 256) < provinceHalf - 340 && abs (z - 256) < provinceHalf - 340
      in if tnId near == tnId t && d > townRadius (tnKind t) + 60 && inside && dry && level && clear && way then Just (x, z) else Nothing
    mounds t = [ (x, z) | r <- roads, tnId t `elem` [rdFrom r, rdTo r], ((a, b), (c, d)) <- zip (rdPath r) (drop 1 (rdPath r)), side <- [26, -26]
               , let len = max 1 (sqrt ((c - a) * (c - a) + (d - b) * (d - b)))
               , let x = (a + c) / 2 + side * (d - b) / len, let z = (b + d) / 2 - side * (c - a) / len
               , let (near, far) = townNear x z, tnId near == tnId t, far > townRadius (tnKind t) + 60, roadDist x z > 22 ]
    names = map snd (sortOn fst [ (hash 734 n 0, s) | (n, s) <- zip [0 ..] (
      [ "The " ++ a ++ " " ++ b | a <- ["Weeping", "Shuttered", "Fallen", "Nameless", "Hollow", "Flooded", "Silent", "Crumbling", "Lightless"], b <- ["Barrow", "Vault", "Ossuary", "Catacomb", "Sepulchre", "Undercroft"] ]
      ++ [ "Saint " ++ a ++ "'s " ++ b | a <- ["Aldhelm", "Brannoc", "Cyra", "Dunstan", "Edda", "Ferrol", "Gudrun", "Hesper"], b <- ["Rest", "Crypt", "Hollow", "Descent"] ]
      ++ [ "The " ++ a ++ "'s Tomb" | a <- ["Tanner", "Widow", "Hangman", "Miller", "Bishop", "Smuggler", "Shepherd", "Baron", "Ferryman", "Chandler"] ]) ])

-- | A compass direction in words, as in "to the north-east".
bearingName :: Float -> Float -> String
bearingName dx dz = "to the " ++ ["north", "north-east", "east", "south-east", "south", "south-west", "west", "north-west"] !! (ffloor (atan2 dx dz / (pi / 4) + 0.5) `mod` 8)

-- | Entrances whose level ground might touch a point.
siteGrid :: M.Map (Int, Int) [(Int, Site)]
siteGrid = M.fromListWith (++) [ ((i, j), [(n, s)]) | (n, s) <- zip [0 ..] sites, let r a = [ffloor ((a - 46) / 64) .. ffloor ((a + 46) / 64)], i <- r (stX s), j <- r (stZ s) ]

-- Ground --------------------------------------------------------------------

-- | Lakes and fens fill whatever is below this height.
waterLevel :: Float
waterLevel = -6

-- | How high up snow lies on the ground, give or take some ragged patches.
snowLine :: Float
snowLine = 62

data Land = Vale | Woods | Heath | Fen | Highland deriving (Eq, Show, Enum, Bounded)

-- | The broad shape of the province, without hills: level around Harrowmere,
-- and walled in by mountains.
elevation :: Float -> Float -> Float
elevation x z = away * (110 * max 0 (rel - 0.08) + 62 * min 0 (rel + 0.1)) + 90 * smooth edge
  where
    rel = 2 * fbm 3 301 4096 (x / 1300) (z / 1300) - 1
    d = sqrt ((x - 256) * (x - 256) + (z - 256) * (z - 256))
    away = smooth (within ((d - 330) / 600))
    edge = within ((max (abs (x - 256)) (abs (z - 256)) - 3740) / 330)

within :: Float -> Float
within = max 0 . min 1

-- | What kind of country a point is in.
landAt :: Float -> Float -> Land
landAt x z
  | e > 22 + ragged = Highland
  | e < -7 + 0.3 * ragged = Fen
  | d < 420 = Vale
  | wet > 0.56 = Woods
  | wet < 0.42 = Heath
  | otherwise = Vale
  where
    e = elevation x z
    ragged = 16 * (noise 303 4096 (x / 60) (z / 60) - 0.5)
    wet = fbm 3 302 4096 (x / 900) (z / 900) + 0.06 * (noise 304 4096 (x / 40) (z / 40) - 0.5)
    d = sqrt ((x - 256) * (x - 256) + (z - 256) * (z - 256))

-- | Ground before anyone dug into it for a crypt.
rough :: Float -> Float -> Float
rough x z = settled
  where
    e = elevation x z
    -- Steeper in the highlands, flatter in the fens.
    k = max 0.45 (min 1.9 (1 + e / 45))
    wild = e + 6 + k * (34 * fbm 4 201 6144 (x * 6 / 512) (z * 6 / 512) - 17)
    -- The road climbs from Harrowmere to the story's crypt.
    climb = if abs (x - 256) < 60 && z > 300 && z < 440 then 5 * smooth (within ((z - 320) / 50)) else 0
    d = roadDist x z
    road = 0.8 * blend 5 26 d
    onRoad = max (wild + (e + 2 + climb - wild) * road) (if d < 30 then waterLevel + 1.4 - 0.45 * max 0 (d - 6) else -1e9)
    (t, td) = townNear x z
    r = townRadius (tnKind t)
    plateau = max (waterLevel + 2.5) (elevation (tnX t) (tnZ t) + 2) + climb
    settled = if td > r + 64 then onRoad else onRoad + (plateau - onRoad) * blend r (r + 64) td

blend :: Float -> Float -> Float -> Float
blend lo hi d = 1 - smooth (within ((d - lo) / (hi - lo)))

-- | Exact height of the ground, level around each crypt.
shape :: Float -> Float -> Float
shape x z = foldl settle (rough x z) (M.findWithDefault [] (ffloor (x / 64), ffloor (z / 64)) siteGrid)
  where
    settle h (i, s) = let level = if i == 0 then 7 else max (waterLevel + 2) (rough (stX s) (stZ s))
                      in h + (level - h) * blend 14 44 (sqrt ((x - stX s) * (x - stX s) + (z - stZ s) * (z - stZ s)))

-- | Height at a corner of the terrain mesh, by cell index.
heightIx :: Int -> Int -> Float
heightIx x z = U.unsafeIndex (heights tx tz) ((z - tz * cellsPerTile) * cellsPerTile + x - tx * cellsPerTile)
  where tx = x `div` cellsPerTile; tz = z `div` cellsPerTile

heights :: Int -> Int -> U.Vector Float
heights = inTiles (U.replicate (cellsPerTile * cellsPerTile) 90) $ \tx tz -> U.generate (cellsPerTile * cellsPerTile) $ \i ->
  let (j, k) = i `quotRem` cellsPerTile
  in shape (fromIntegral (tx * cellsPerTile + k) * cellM) (fromIntegral (tz * cellsPerTile + j) * cellM)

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
