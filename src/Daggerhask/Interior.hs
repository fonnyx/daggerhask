-- | The insides of taverns, shops and chapels. Each occupies the very spot
-- where its building stands on the surface, so that a position says which one
-- it is in, and directions and distances mean the same indoors and out.
module Daggerhask.Interior (Room (..), buildIndoors, roomAt, roomBehind) where

import Prelude hiding (cos, sin)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V

import Daggerhask.Noise
import Daggerhask.Overworld
import Daggerhask.Palette
import Daggerhask.Province (groundAt)
import Daggerhask.Sprites
import Daggerhask.Texture (Tex (..))
import Daggerhask.Trig (cos, sin)
import Daggerhask.World

data Room = Room
  { rmUse :: !Service
  , rmName :: String
  , rmInside, rmOutside :: (Float, Float, Float)  -- ^ x, z and yaw on either side of the door
  , rmFolk :: Double -> [(Look, Float, Float)]    -- ^ who is there at some time by the clock, keeper first
  , rmChunks :: [Chunk]
  , rmProps :: [Prop]
  , rmObstacles :: [Obstacle]
  , rmPortals :: [Portal]
  , rmSolid :: Float -> Float -> Bool
  , rmFloor, rmCeil :: Float -> Float -> Float
  }

-- | A room in its own terms: metres across from the middle and in from the
-- door's wall, looking in from the door.
data Plan = Plan
  { plBoxes :: [Box]       -- ^ what is seen
  , plBlocks :: [Block]    -- ^ what is bumped into
  , plPanels :: [Panel]
  , plThings :: [Thing]
  , plLights :: [Light]
  , plSeats :: [(Float, Float)]            -- ^ where drinkers sit
  , plKeeper :: (Look, Float, Float)
  , plVisitors :: [(Look, Float, Float)]   -- ^ others who come by day
  , plSpots :: [(Service, String, Float, Float)]
  }

-- | Extent across, in and up.
data Box = Box !Tex !(Float, Float) !(Float, Float) !(Float, Float)

-- | Extent across and in, and height. Nobody can see over a tall one.
data Block = Block !(Float, Float) !(Float, Float) !Float

-- | A picture hung on a wall: a corner of its foot, the opposite corner, both
-- as across, in and up, and how many times it repeats across.
data Panel = Panel !Tex !(Float, Float, Float) !(Float, Float, Float) !Float

-- | A billboard: across, in and up, its size, and the radius of its solid part.
data Thing = Thing !Sprite !(Float, Float, Float) !(Float, Float) !Float

-- | Across, in, up, strength and reach.
data Light = Light !Float !Float !Float !Float !Float

buildIndoors :: Level
buildIndoors = Level
  { lvArea = Indoors
  , lvChunksNear = \x z _ -> here [] rmChunks x z
  , lvFloor = \x _ z -> here 0 (\r -> rmFloor r x z) x z
  , lvCeil = \x _ z -> here 3 (\r -> rmCeil r x z) x z
  , lvFloors = \x z -> here [] (\r -> [rmFloor r x z]) x z
  , lvSolid = \x _ z -> here True (\r -> rmSolid r x z) x z
  , lvDeep = \_ _ -> False
  , lvPropsNear = \x z _ -> here [] rmProps x z
  , lvObstacles = here [] rmObstacles
  , lvPortals = concatMap rmPortals (M.elems rooms)
  , lvPortalsNear = here [] rmPortals
  , lvDoors = V.empty
  , lvLevers = []
  , lvTraps = V.empty
  , lvWater = const Nothing
  , lvHidden = const Nothing
  , lvSpawns = []  -- people come and go: see 'rmFolk'
  , lvLoot = []
  , lvStart = case M.elems rooms of (r : _) | (x, z, yaw) <- rmInside r -> ((x, rmFloor r x z, z), yaw); _ -> ((0, 0, 0), 0)
  , lvCell = mapCell
  , lvStoreys = 1
  , lvStorey = const 0
  , lvMapCell = \_ i j -> let x = (fromIntegral i + 0.5) * mapCell; z = (fromIntegral j + 0.5) * mapCell in here 0 (drawn x z) x z
  , lvLead = id
  , lvWay = \_ _ to -> to
  }
  where
    here d f x z = maybe d f (roomAt x z)
    mapCell = 0.5
    drawn x z r
      | or [ abs (ptX q - x) < 0.6 && abs (ptZ q - z) < 0.6 | q <- rmPortals r, ptService q == LeaveHouse ] = col Gold 11
      | rmSolid r x z = col Brown 5
      | rmFloor r x z > foot + 0.4 || or [ abs (obX o - x) < 0.25 && abs (obZ o - z) < 0.25 | o <- rmObstacles r ] = col Brown 9
      | otherwise = col (if rmUse r == Temple then Stone else Tan) 11
      where foot = let (a, b, _) = rmInside r in rmFloor r a b

-- | The room at a point, walls included, if a building there has one.
roomAt :: Float -> Float -> Maybe Room
roomAt x z = case [ r | b <- buildingsNear x z, abs (x - bX b) < halfX b, abs (z - bZ b) < halfZ b, Just r <- [M.lookup (doorKey (doorOf b)) rooms] ] of
  r : _ -> Just r
  [] -> Nothing

-- | The room behind a door on the surface.
roomBehind :: Float -> Float -> Maybe Room
roomBehind x z = M.lookup (doorKey (x, z)) rooms

doorKey :: (Float, Float) -> (Int, Int)
doorKey (x, z) = (round (2 * x), round (2 * z))

-- | Every room, furnished when somebody first goes in.
rooms :: M.Map (Int, Int) Room
rooms = M.fromList [ (doorKey (doorOf b), furnish b) | b <- buildings, bUse b `elem` [Tavern, Store, Temple, Enchanter] ]

-- | How thick the walls are.
wall :: Float
wall = 0.3

furnish :: Building -> Room
furnish b = Room
  { rmUse = bUse b, rmName = bName b
  , rmInside = facing (at middle 1.1) inward
  , rmOutside = let (x, z) = doorOf b in facing (x - 1.4 * sin inward, z - 1.4 * cos inward) (inward + pi)
  , rmFolk = \clock -> [ (l, x, z) | (l, u, d) <- plKeeper pl : company clock, let (x, z) = at u d ]
  , rmChunks = V.toList (mkChunks 4 (shell ++ concatMap box (plBoxes pl) ++ concatMap panel (plPanels pl)))
  , rmProps = [ Prop s x (foot + y) z w h | Thing s (u, d, y) (w, h) _ <- plThings pl, let (x, z) = at u d ]
  , rmObstacles = [ Obstacle x z r (foot + y + h) | Thing _ (u, d, y) (_, h) r <- plThings pl, r > 0, let (x, z) = at u d ]
  , rmPortals = let (x, z) = doorOf b in Portal x foot z LeaveHouse "Way out" : [ Portal px foot pz s n | (s, n, u, d) <- plSpots pl, let (px, pz) = at u d ]
  , rmSolid = \x z -> let (u, d) = within x z in abs u > half || d < 0 || d > deep || blockTop u d > 1.6
  , rmFloor = \x z -> foot + uncurry blockTop (within x z)
  , rmCeil = \x z -> foot + uncurry ceiling' (within x z)
  }
  where
    -- Which way is in, and the change between a room's own terms and the map.
    inward = case bFacing b of West -> pi / 2; East -> -pi / 2; South -> 0; North -> pi
    sideways = bFacing b `elem` [East, West]
    facing (x, z) yaw = (x, z, yaw)
    at u d = case bFacing b of
      West -> (bX b - halfX b + wall + d, bZ b + u)
      East -> (bX b + halfX b - wall - d, bZ b + u)
      South -> (bX b + u, bZ b - halfZ b + wall + d)
      North -> (bX b + u, bZ b + halfZ b - wall - d)
    within x z = case bFacing b of
      West -> (z - bZ b, x - (bX b - halfX b + wall))
      East -> (z - bZ b, bX b + halfX b - wall - x)
      South -> (x - bX b, z - (bZ b - halfZ b + wall))
      North -> (x - bX b, bZ b + halfZ b - wall - z)
    (half, deep) = if sideways then (halfZ b - wall, 2 * halfX b - 2 * wall) else (halfX b - wall, 2 * halfZ b - 2 * wall)
    (across, along) = if sideways then (bNZ b, bNX b) else (bNX b, bNZ b)
    foot = minimum [ groundAt (bX b + i * halfX b) (bZ b + j * halfZ b) | i <- [-1, 1], j <- [-1, 1] ]
    -- The middle of the bay that the door is in.
    middle = (fromIntegral (across `div` 2) + 0.5) * 2 * half / fromIntegral across - half
    pl = case bUse b of
      Tavern -> tavern seed half deep middle
      Store -> shop half deep middle
      Enchanter -> study half deep middle
      _ -> chapel seed half deep middle
    seed = round (bX b) * 7919 + round (bZ b)

    blockTop u d = maximum (0 : [ h | Block (u0, u1) (d0, d1) h <- plBlocks pl, u > u0, u < u1, d > d0, d < d1 ])

    -- Few by day, a crowd in the evening, and hardly anyone after midnight.
    company clock
      | bUse b == Tavern = [ (LPatron (hashI 6 771 seed i), u, d) | (i, (u, d)) <- zip [0 ..] (plSeats pl), hash (772 + seed) day i < crowd ]
      | hour >= 8 && hour < 19 = [ v | (i, v) <- zip [0 ..] (plVisitors pl), hash (773 + seed) day i < 0.6 ]
      | otherwise = []
      where
        (day, minute) = timeOfDay clock
        hour = minute / 60
        crowd | hour < 6 = 0.12
              | hour < 17 = 0.4
              | otherwise = 0.9 :: Float

    -- Chapels are open to the roof, which slopes as it does outside.
    vaulted = bUse b == Temple
    eaves = if vaulted then storey * fromIntegral (bStories b) else storey
    ridgeInward = (bNX b >= bNZ b) == sideways
    span' = if ridgeInward then half else deep / 2
    slope o = eaves + 1.05 * (span' - abs o)
    ceiling' u d | not vaulted = eaves
                 | ridgeInward = slope u
                 | otherwise = slope (d - deep / 2)

    light u d y = min 1.3 (0.5 + sum [ k * (1 - r / reach) ^ (2 :: Int) | Light lu ld ly k reach <- plLights pl
                                     , let r = sqrt ((lu - u) ^ (2 :: Int) + (ld - d) ^ (2 :: Int) + (ly - y) ^ (2 :: Int)), r < reach ])

    -- A surface cut into pieces, so that the light on it varies smoothly.
    -- Given shares of the way across and up: place, then texel.
    sheet :: Tex -> Float -> Int -> Int -> (Float -> Float -> (Float, Float, Float, Float, Float)) -> [Tri]
    sheet t dim n m f = concat [ quad t (v i j) (v (i + 1) j) (v (i + 1) (j + 1)) (v i (j + 1)) | i <- [0 .. n - 1], j <- [0 .. m - 1] ]
      where v i j = let (u, d, y, tu, tv) = f (fromIntegral i / fromIntegral n) (fromIntegral j / fromIntegral m); (x, z) = at u d
                    in Vtx x (foot + y) z tu tv (dim * light u d y)
    pieces len = max 1 (ceiling (len / 1.1))

    box (Box t (u0, u1) (d0, d1) (y0, y1)) = concat
      [ side (\s -> (u0 + s * (u1 - u0), d0)) (u1 - u0) 1, side (\s -> (u0 + s * (u1 - u0), d1)) (u1 - u0) 0.9
      , side (\s -> (u0, d0 + s * (d1 - d0))) (d1 - d0) 0.8, side (\s -> (u1, d0 + s * (d1 - d0))) (d1 - d0) 0.8
      , lid y1 1.05, if y0 > 0 then lid y0 0.55 else [] ]
      where
        k = case t of TBoards -> 40; TCarpet -> 64 / (u1 - u0); _ -> 24
        side place len dim = sheet t dim (pieces len) (pieces (y1 - y0)) (\s v -> let (u, d) = place s; y = y0 + v * (y1 - y0) in (u, d, y, s * len * k, 64 - y * k))
        -- Boards run the long way.
        lid y dim = sheet t dim (pieces (u1 - u0)) (pieces (d1 - d0)) (\s v ->
          let a = s * (u1 - u0); c = v * (d1 - d0) in if u1 - u0 > d1 - d0 then (u0 + a, d0 + c, y, c * k, a * k) else (u0 + a, d0 + c, y, a * k, c * k))

    panel (Panel t (u0, d0, y0) (u1, d1, y1) times) = sheet t 1 (pieces (abs (u1 - u0) + abs (d1 - d0))) (pieces (y1 - y0)) (\s v ->
      (u0 + s * (u1 - u0), d0 + s * (d1 - d0), y0 + v * (y1 - y0), 0.01 + s * (64 * times - 0.02), 63.99 - v * 63.98))

    -- Walls, floor and ceiling. Doors and windows are where they are outside.
    shell = floorboards ++ overhead ++ concat
      [ sheet (tex f i s) dim 3 3 (\p q -> let (u, d) = along' ((fromIntegral i + p) / fromIntegral n) in (u, d, storey * (fromIntegral s + q), 0.01 + p * 63.98, 63.99 - q * 63.98))
      | (f, n, dim, along') <- walls, i <- [0 .. n - 1], s <- [0 .. (if vaulted then bStories b else 1) - 1] ]
    walls =
      [ (bFacing b, across, 0.95, \p -> (p * 2 * half - half, 0)), (opposite (bFacing b), across, 1, \p -> (p * 2 * half - half, deep))
      , (low, along, 0.88, \p -> (-half, run p * deep)), (high, along, 0.88, \p -> (half, run p * deep)) ]
    (low, high) = if sideways then (South, North) else (West, East)
    run p = if bFacing b `elem` [West, South] then p else 1 - p
    opposite f = case f of North -> South; South -> North; East -> West; West -> East
    (plain, windowed, doored) | bStone b = (TAshlar, TAshlarWindow, TAshlarDoor)
                              | otherwise = (TTimber, TTimberWindow, TTimberDoor)
    tex f i s = case bayAt b f i s of Plain -> plain; Windowed -> windowed; Doored -> doored

    floorboards = sheet (if vaulted then TFlagstone else TBoards) 1 (pieces (2 * half)) (pieces deep) (\s v ->
      let u = s * 2 * half - half; d = v * deep in (u, d, 0, (u + half) * 24, d * 24))
    overhead
      | not vaulted = sheet TBoards 0.6 (pieces (2 * half)) (pieces deep) (\s v -> let u = s * 2 * half - half; d = v * deep in (u, d, eaves, d * 24, (u + half) * 24))
          ++ concat [ box (Box TBoards (-half, half) (d - 0.12, d + 0.12) (eaves - 0.26, eaves)) | i <- [1 .. 3 :: Int], let d = fromIntegral i * deep / 4 ]
      | ridgeInward = concat [ sheet TBoards 0.7 4 (pieces deep) (\s v -> let u = o * half * (1 - s) in (u, v * deep, slope u, v * deep * 24, s * half * 34)) | o <- [-1, 1] ]
          ++ concat [ gable (\o -> (o, d)) | d <- [0, deep] ]
          ++ concat [ box (Box TBoards (-half, half) (d - 0.12, d + 0.12) (eaves - 0.12, eaves + 0.12)) | i <- [1, 2 :: Int], let d = fromIntegral i * deep / 3 ]
      | otherwise = concat [ sheet TBoards 0.7 4 (pieces (2 * half)) (\s v -> let o' = o * span' * (1 - s); u = v * 2 * half - half in (u, deep / 2 + o', slope o', u * 24, s * span' * 34)) | o <- [-1, 1] ]
          ++ concat [ gable (\o -> (u, deep / 2 + o)) | u <- [-half, half] ]
          ++ concat [ box (Box TBoards (u - 0.12, u + 0.12) (0, deep) (eaves - 0.12, eaves + 0.12)) | i <- [1 .. 3 :: Int], let u = fromIntegral i * half / 2 - half ]
    gable place = sheet plain 0.85 8 2 (\s v -> let o = (2 * s - 1) * span'; y = eaves + v * (slope o - eaves); (u, d) = place o in (u, d, y, 32 + o * 64 / 3, 64 - y * 20))

-- | A bar across the back, a hearth at one side, and tables at the other.
tavern :: Int -> Float -> Float -> Float -> Plan
tavern seed half deep middle = Plan
  { plBoxes =
      [ Box TBoards (-half, barEnd) (bar + 0.06, bar + 0.6) (0, 1), Box TBoards (-half, barEnd + 0.08) (bar - 0.04, bar + 0.68) (1, 1.08)
      , Box TBrick (half - 0.7, half) (hearth - 1.3, hearth - 0.6) (0, 1.1), Box TBrick (half - 0.7, half) (hearth + 0.6, hearth + 1.3) (0, 1.1)
      , Box TBrick (half - 0.7, half) (hearth - 1.3, hearth + 1.3) (1.1, storey), Box TBoards (half - 0.86, half - 0.6) (hearth - 1.4, hearth + 1.4) (1.24, 1.34)
      , Box TFlagstone (half - 1.2, half) (hearth - 0.9, hearth + 0.9) (0, 0.05), Box TBoards (-half, barEnd) (deep - 0.36, deep) (0, 2.1) ]
      ++ concat [ [Box TBoards (u - 0.55, u + 0.55) (d - 0.55, d + 0.55) (0.72, 0.8), Box TBoards (u - 0.1, u + 0.1) (d - 0.1, d + 0.1) (0, 0.72), Box TBoards (u - 0.35, u + 0.35) (d - 0.08, d + 0.08) (0, 0.08)] | (u, d) <- tables ]
  , plBlocks =
      [ Block (-half, barEnd + 0.08) (bar - 0.04, bar + 0.68) 1.08, Block (half - 0.7, half + 1) (hearth - 1.3, hearth + 1.3) storey
      , Block (-half - 1, barEnd) (deep - 0.36, deep + 1) 2.1 ] ++ [ Block (u - 0.55, u + 0.55) (d - 0.55, d + 0.55) 0.8 | (u, d) <- tables ]
  , plPanels = [ Panel TBottles (-half, deep - 0.38, 0) (barEnd, deep - 0.38, 2.1) (fromIntegral (round ((barEnd + half) / 1.7) :: Int))
               , Panel TVault (half - 0.04, hearth - 0.6, 0) (half - 0.04, hearth + 0.6, 1.1) 0.5 ]
  , plThings =
      [ Thing (SHearth 0) (half - 0.42, hearth, 0.03) (0.95, 0.95) 0, Thing (SLamp 0) (middle, deep * 0.36, storey - 1.1) (0.5, 1.1) 0
      , Thing SBarrel (half - 0.6, deep - 0.6, 0) (1.1, 1.1) 0.32, Thing SBarrel (half - 0.6, 0.6, 0) (1.1, 1.1) 0.32
      , Thing STankard (middle - 0.9, bar + 0.3, 1.08) (0.26, 0.26) 0, Thing STankard (middle + 0.7, bar + 0.25, 1.08) (0.26, 0.26) 0, Thing (SCandle 0) (middle - 2.1, bar + 0.32, 1.08) (0.32, 0.32) 0 ]
      ++ concat [ [Thing (SCandle 0) (u, d, 0.8) (0.32, 0.32) 0, Thing STankard (u + 0.3, d - 0.2, 0.8) (0.24, 0.24) 0] | (u, d) <- tables ]
      ++ [ Thing SStool (u, d, 0) (0.5, 0.5) 0.18 | (u, d, True) <- places ]
  , plLights = Light (half - 1) hearth 0.8 1 7 : Light middle (deep * 0.36) 2.4 0.5 5.5 : Light (middle - 2.1) (bar + 0.3) 1.4 0.3 3 : [ Light u d 1.1 0.35 2.6 | (u, d) <- tables ]
  , plSeats = [ (u, d) | (u, d, False) <- places ]
  , plKeeper = (LInnkeeper, middle, bar + 1.15), plVisitors = [], plSpots = [] }
  where
    bar = deep - 2.3
    barEnd = half - 1.3
    hearth = 3.7
    tables = [ (u, d) | u <- if half > 5 then [-half + 1.5, middle - 2.8] else [-half + 1.5], d <- [1.6, 4.1] ]
    -- About three seats to a table, and whether each is an empty stool.
    places = [ (u + 0.88 * i, d + 0.88 * j, hash 775 seed k < 0.3)
             | (k, ((u, d), (i, j))) <- zip [0 ..] [ (t, o) | t <- tables, o <- [(-1, 0), (1, 0), (0, -1), (0, 1)] ], hash 774 seed k < 0.8 ]

-- | A counter before shelves of goods, weapons on one wall and mail by the other.
shop :: Float -> Float -> Float -> Plan
shop half deep middle = Plan
  { plBoxes =
      [ Box TBoards (middle - 1.9, middle + 1.9) (bar + 0.06, bar + 0.6) (0, 0.98), Box TBoards (middle - 1.98, middle + 1.98) (bar - 0.04, bar + 0.68) (0.98, 1.06)
      , Box TBoards (-half, half) (deep - 0.36, deep) (0, 2.2)
      , Box TBoards (-half + 0.1, -half + 0.95) (0.25, 1.1) (0, 0.85), Box TBoards (-half + 0.2, -half + 0.75) (0.35, 0.9) (0.85, 1.4), Box TBoards (half - 0.8, half - 0.1) (4.7, 5.5) (0, 0.7) ]
  , plBlocks =
      [ Block (middle - 1.98, middle + 1.98) (bar - 0.04, bar + 0.68) 1.06, Block (-half - 1, half + 1) (deep - 0.36, deep + 1) 2.2
      , Block (-half, -half + 0.95) (0, 1.1) 1.4, Block (half - 0.8, half) (4.7, 5.5) 0.7 ]
  , plPanels = [ Panel TGoods (-half, deep - 0.38, 0) (half, deep - 0.38, 2.2) (fromIntegral (round (half / 0.9) :: Int)), Panel TRack (-half + 0.05, 1.7, 0.7) (-half + 0.05, 4.7, 2.3) 2 ]
  , plThings =
      [ Thing SMail (half - 0.6, 1.9, 0) (1, 2) 0.3, Thing SMail (half - 0.6, 3.4, 0) (1, 2) 0.3, Thing SBarrel (half - 0.6, 0.6, 0) (1.1, 1.1) 0.32
      , Thing SPotion (middle + 1.2, bar + 0.3, 1.06) (0.34, 0.34) 0, Thing SPotion (middle + 1.5, bar + 0.22, 1.06) (0.34, 0.34) 0, Thing (SCandle 0) (middle - 1.4, bar + 0.32, 1.06) (0.32, 0.32) 0
      , Thing (SLamp 0) (middle, 3, storey - 1.1) (0.5, 1.1) 0, Thing (SLamp 0) (-half + 1.2, 3.2, storey - 1.1) (0.5, 1.1) 0 ]
  , plLights = [Light middle 3 2.4 0.6 6, Light (-half + 1.2) 3.2 2.3 0.6 5, Light (middle - 1.4) (bar + 0.3) 1.5 0.5 4, Light (half - 1.2) 2.6 2 0.3 4]
  , plSeats = [], plKeeper = (LMerchant, middle, bar + 1.2), plVisitors = [(LVillager 3, half - 1.5, 5.1)]
  , plSpots = [(WeaponRack, "Weapon rack", -half + 0.05, 3.2)] }
  where bar = deep - 2.5

-- | A table of glass and candles before shelves of jars, with crystals about.
study :: Float -> Float -> Float -> Plan
study half deep middle = Plan
  { plBoxes =
      [ Box TCarpet (middle - 1.3, middle + 1.3) (0.9, table - 0.5) (0, 0.015)
      , Box TBoards (middle - 1.2, middle + 1.2) (table + 0.06, table + 0.7) (0, 0.9), Box TLinen (middle - 1.3, middle + 1.3) (table - 0.02, table + 0.78) (0.9, 0.97)
      , Box TBoards (-half, half) (deep - 0.36, deep) (0, 2.2), Box TBoards (-half, -half + 0.36) (1.6, 4.4) (0, 2.2) ]
  , plBlocks =
      [ Block (middle - 1.3, middle + 1.3) (table - 0.02, table + 0.78) 0.97, Block (-half - 1, half + 1) (deep - 0.36, deep + 1) 2.2
      , Block (-half - 1, -half + 0.36) (1.6, 4.4) 2.2 ]
  , plPanels = [ Panel TBottles (-half, deep - 0.38, 0) (half, deep - 0.38, 2.2) (fromIntegral (round (half / 0.9) :: Int)), Panel TBottles (-half + 0.38, 1.6, 0) (-half + 0.38, 4.4, 2.2) 2 ]
  , plThings =
      [ Thing SCrystal (half - 0.6, 1.4, 0) (0.9, 0.9) 0.3, Thing SCrystal (half - 0.7, deep - 1, 0) (1.1, 1.1) 0.32, Thing SUrn (half - 0.5, 4, 0) (0.8, 0.8) 0.28
      , Thing SCrystal (middle + 0.8, table + 0.38, 0.97) (0.4, 0.4) 0, Thing SPotion (middle + 0.3, table + 0.3, 0.97) (0.3, 0.3) 0, Thing (SCandle 0) (middle - 0.9, table + 0.38, 0.97) (0.32, 0.32) 0
      , Thing (SCandles 0) (-half + 0.8, 5, 0) (0.45, 1.8) 0.14, Thing (SCandles 0) (half - 0.4, 2.7, 0) (0.45, 1.8) 0.14 ]
  , plLights = [Light middle (table - 0.3) 1.5 0.6 5, Light (-half + 0.8) 4.8 1.7 0.5 4.5, Light (half - 0.6) 2.7 1.7 0.5 4.5, Light middle 1.2 2.2 0.3 4]
  , plSeats = [], plKeeper = (LEnchanter, middle, table + 1.3), plVisitors = [], plSpots = [] }
  where table = deep - 2.6

-- | Pews either side of an aisle, leading to a flame on an altar.
chapel :: Int -> Float -> Float -> Float -> Plan
chapel seed half deep middle = Plan
  { plBoxes =
      [ Box TCarpet (middle - 0.6, middle + 0.6) (0.05, dais) (0, 0.015), Box TFlagstone (left, right) (dais, deep) (0, step), Box TAshlar (middle - 0.95, middle + 0.95) (altar + 0.05, altar + 0.75) (step, 1.1), Box TLinen (middle - 1, middle + 1) (altar, altar + 0.8) (1.1, 1.16) ]
      ++ concat [ [Box TBoards (a, b) (d, d + 0.07) (0, 0.92), Box TBoards (a, b) (d + 0.07, d + 0.46) (0.38, 0.45), Box TBoards (a - 0.05, a + 0.02) (d, d + 0.48) (0, 0.7), Box TBoards (b - 0.02, b + 0.05) (d, d + 0.48) (0, 0.7)] | (a, b, d) <- pews ]
  , plBlocks = [Block (left, right) (dais, deep + 1) step, Block (middle - 1, middle + 1) (altar, deep + 1) 1.16] ++ [ Block (a - 0.05, b + 0.05) (d, d + 0.48) 0.92 | (a, b, d) <- pews ]
  , plPanels = [ Panel TLinen (middle - 0.55, altar - 0.01, 0.35) (middle + 0.55, altar - 0.01, 1.16) 1, Panel TGlass (middle - 1, deep - 0.03, 1.35) (middle + 1, deep - 0.03, 3.15) 1 ]
  , plThings =
      [ Thing (SFire 0) (middle, altar + 0.4, 1.12) (0.6, 0.6) 0 ]
      ++ [ Thing (SCandles 0) (middle + o, altar + 0.4, step) (0.45, 1.8) 0.14 | o <- [-1.6, 1.6] ]
  , plLights = [Light middle (altar - 0.2) 1.7 0.8 7.5, Light (middle - 1.6) altar 1.9 0.4 4, Light (middle + 1.6) altar 1.9 0.4 4, Light middle 2 3 0.25 5]
  , plSeats = [], plKeeper = (LAcolyte, middle - 0.75, dais + 0.45)
  , plVisitors = [ (LVillager (hashI 6 776 seed 0), middle - 1.4, 3.75), (LVillager (hashI 6 776 seed 1), middle + 1.5, 2.45) ]
  , plSpots = [] }
  where
    step = 0.2
    altar = deep - 0.8  -- against the wall, so that nobody can drop behind it
    dais = deep - 2.1
    left = max (-half) (middle - 2.6); right = min half (middle + 2.6)
    pews = [ (a, b, d) | d <- [1.6, 2.9, 4.2], (a, b) <- [(-half + 0.7, middle - 0.85), (middle + 0.85, half - 0.35)] ]
