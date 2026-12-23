-- | Crypts: a generator, which lays out rooms on a jittered lattice joined by a
-- spanning tree of corridors (plus some loops), and the building of a level
-- from any plan. Plans may have several storeys, one over another, though the
-- generator does not make use of that yet.
module Daggerhask.Dungeon
  ( CryptSpec (..), Goal (..), Node, Cell (..), Chamber (..), Plan (..), plan, buildCrypt, buildPlan
  , cellSize, flightRise, reachable, nextTo, nodeAt
  ) where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Noise
import Daggerhask.Palette
import Daggerhask.Sprites
import Daggerhask.Texture (Tex (..))
import Daggerhask.World

-- | What waits in the deepest room.
data Goal = Story | Slay !Look | Fetch | Rescue !Look
  | Deliver !Int  -- ^ nothing: the job is to carry something to a settlement
  deriving (Eq, Show, Read)

-- | Everything a crypt is generated from. Tier 0 is the story's crypt.
data CryptSpec = CryptSpec { csSeed, csTier :: !Int, csGoal :: !Goal } deriving (Eq, Show, Read)

-- | A cell's place in a plan: x, z and storey. Storeys only tell apart the
-- cells of one column, and are numbered upwards.
type Node = (Int, Int, Int)

data Cell = Cell
  { cFloor, cCeil :: !Float
  , cRoom :: !Int                   -- ^ -1 is a corridor or stairs
  , cStairs :: !(Maybe (Int, Int))  -- ^ which way they climb, if it is full of them. They rise from 'cFloor' by 'flightRise'
  } deriving (Eq, Show)

-- | Corner cell, storey, width and depth.
data Chamber = Chamber !Int !Int !Int !Int !Int

data Plan = Plan
  { plCells :: M.Map Node Cell
  , plStart, plBoss :: Node   -- ^ centre cells of the first and furthest rooms
  , plRooms :: [(Int, Chamber)]
  }

-- | The highest step between flat cells is 'maxStep'.
cellSize, maxStep :: Float
cellSize = 2.5
maxStep = 0.5

-- | Steps in a cell full of stairs, and how far they rise altogether.
treads :: Int
treads = 5

flightRise :: Float
flightRise = 1.5

slots, slotSize, gridSize, maxStoreys :: Int
slots = 4
slotSize = 11
gridSize = slots * slotSize
maxStoreys = 4

around :: (Int, Int) -> [(Int, Int)]
around (x, z) = [(x + 1, z), (x - 1, z), (x, z + 1), (x, z - 1)]

mid :: Int -> Float
mid i = (fromIntegral i + 0.5) * cellSize

-- | The height of a cell's floor at a point in it.
floorIn :: Cell -> Float -> Float -> Float
floorIn c x z = case cStairs c of
  Nothing -> cFloor c
  Just (dx, dz) ->
    let across a = a / cellSize - fromIntegral (ffloor (a / cellSize))
        along | dx > 0 = across x | dx < 0 = 1 - across x | dz > 0 = across z | otherwise = 1 - across z
    in cFloor c + treadTop (max 0 (min (treads - 1) (ffloor (along * fromIntegral treads))))

-- | How far each step is above the foot of the stairs.
treadTop :: Int -> Float
treadTop i = flightRise * fromIntegral (i + 1) / fromIntegral treads

-- | The cells above one another at x and z, lowest first.
column :: M.Map Node Cell -> (Int, Int) -> [(Node, Cell)]
column cells (x, z) = [ (n, c) | k <- [0 .. maxStoreys - 1], let n = (x, z, k), Just c <- [M.lookup n cells] ]

-- | The cells that can be walked to straight from another, and back again.
-- Stairs are used only from their ends.
nextTo :: M.Map Node Cell -> Node -> [Node]
nextTo cells n@(x, z, _) =
  [ n' | Just c <- [M.lookup n cells], d@(dx, dz) <- around (0, 0), endways d c
  , (n', c') <- column cells (x + dx, z + dz), endways d c'
  , let edge s q (a, b) = floorIn q (mid a + s * 0.499 * cellSize * fromIntegral dx) (mid b + s * 0.499 * cellSize * fromIntegral dz)
  , let y = edge 1 c (x, z); y' = edge (-1) c' (x + dx, z + dz)
  , abs (y - y') <= maxStep + 1e-3, min (cCeil c) (cCeil c') - max y y' >= 1.9 ]
  where endways (dx, dz) = maybe True (\(sx, sz) -> sx * dz == sz * dx) . cStairs

-- | Cells reachable from a cell, with their walking distance.
reachable :: M.Map Node Cell -> Node -> M.Map Node Int
reachable cells start = go (M.singleton start 0) [start]
  where
    go seen [] = seen
    go seen frontier =
      let next = S.toList (S.fromList [ n | c <- frontier, n <- nextTo cells c, M.notMember n seen ])
          d = 1 + maximum (map (seen M.!) frontier)
      in go (foldr (\n -> M.insert n d) seen next) next

-- | The cell someone standing at a place is in.
nodeAt :: M.Map Node Cell -> Place -> Node
nodeAt cells (x, y, z) = case column cells (cx, cz) of
  [] -> (cx, cz, 0)
  cs@((lowest, _) : _) -> last (lowest : [ n | (n, c) <- cs, floorIn c x z <= y + climb ])
  where cx = ffloor (x / cellSize); cz = ffloor (z / cellSize)

plan :: Int -> Plan
plan seed = Plan cells start boss rooms
  where
    rooms = [ (b * slots + a, room a b) | b <- [0 .. slots - 1], a <- [0 .. slots - 1] ]
    rnd n k i = hashI n (seed * 31 + k) i 7
    room a b =
      let i = b * slots + a
          w = 4 + rnd 5 1 i; d = 4 + rnd 5 2 i
      in Chamber (a * slotSize + 1 + rnd (slotSize - 1 - w) 3 i) (b * slotSize + 1 + rnd (slotSize - 1 - d) 4 i) 0 w d
    roomMap = M.fromList rooms
    centre i = let Chamber x z _ w d = roomMap M.! i in (x + w `div` 2, z + d `div` 2)
    -- Every room links back towards the first one, sometimes twice for a loop.
    links = [ (i, j) | (i, _) <- rooms, j <- targets i ]
    targets i =
      let a = i `mod` slots; b = i `div` slots
      in case (a > 0, b > 0) of
           (True, True) | rnd 4 5 i == 0 -> [i - 1, i - slots]
                        | rnd 2 6 i == 0 -> [i - 1]
                        | otherwise -> [i - slots]
           (True, False) -> [i - 1]
           (False, True) -> [i - slots]
           _ -> []
    corridor (i, j) =
      let (x0, z0) = centre i; (x1, z1) = centre j
      in [ (x, z0) | x <- [min x0 x1 .. max x0 x1] ] ++ [ (x1, z) | z <- [min z0 z1 .. max z0 z1] ]
    pillar i (Chamber x z _ w d) (cx, cz) =
      w >= 7 && d >= 7 && (cx - x) `mod` 3 == 1 && (cz - z) `mod` 3 == 1 && (cx, cz) `notElem` concatMap corridor links
        && (cx, cz) /= centre i
    roomCells = M.fromList
      [ ((x, z), i) | (i, r@(Chamber x0 z0 _ w d)) <- rooms, x <- [x0 .. x0 + w - 1], z <- [z0 .. z0 + d - 1]
      , not (pillar i r (x, z)) ]
    owner = M.union roomCells (M.fromList [ (c, -1) | l <- links, c <- corridor l ])
    wanted i = if i == 0 then 0 else fromIntegral (rnd 9 7 i - 6) * maxStep * 1.5 :: Float
    -- Lower floors until no step between neighbours exceeds 'maxStep'.
    floors = settle (M.map (\i -> if i < 0 then 99 else wanted i) owner)
    settle m =
      let m' = M.mapWithKey (\c h -> minimum (h : [ q + maxStep | n <- around c, Just q <- [M.lookup n m] ])) m
      in if m' == m then m else settle m'
    cells = M.fromList [ (ground c, Cell f (f + height i) i Nothing) | (c, i) <- M.toList owner, let f = floors M.! c ]
    ground (x, z) = (x, z, 0)
    height i = if i < 0 then 2.9 else 3.6 + 0.5 * fromIntegral (rnd 4 8 i)
    start = ground (centre 0)
    dist = reachable cells start
    boss = snd (maximum [ (M.findWithDefault 0 c dist, c) | (i, _) <- rooms, i /= 0, let c = ground (centre i) ])

buildCrypt :: CryptSpec -> Level
buildCrypt spec = buildPlan spec (plan (csSeed spec))

-- | Build and fill a crypt laid out by some plan.
buildPlan :: CryptSpec -> Plan -> Level
buildPlan (CryptSpec seed tier goal) pl = Level
  { lvArea = Crypt
  , lvChunksNear = \_ _ _ -> chunks
  , lvFloor = \x y z -> maybe 0 (\c -> floorIn c x z) (standing x y z)
  , lvCeil = \x y z -> maybe 3 cCeil (standing x y z)
  , lvFloors = \x z -> [ floorIn c x z | c <- here x z ]
  , lvSolid = \x y z -> not (any (\c -> floorIn c x z <= y && y <= cCeil c) (here x z))
  , lvDeep = \_ _ -> False
  , lvObstacles = \_ _ -> []
  , lvPropsNear = \_ _ _ -> props
  , lvPortals = portals
  , lvPortalsNear = \_ _ -> portals
  , lvDoors = V.fromList doors
  , lvSpawns = spawns
  , lvLoot = loot
  , lvStart = (centreOf gateNode, 0)
  , lvCell = cellSize
  , lvMapCell = \x z -> case stack x z of
      [] -> 0
      c : _ | cRoom c < 0 -> col Tan 8
            | otherwise -> col Tan (11 + cFloor c * 0.5)
  }
  where
    cells = plCells pl
    chunks = V.toList (mkChunks (4 * cellSize) (concatMap cellTris (M.toList cells) ++ gate))
    props = [ Prop (STorch 0) x (y - 0.5) z 0.5 1 | (x, y, z) <- torches ]
    portals = [Portal (mid gx) (maybe 0 cFloor (M.lookup gateNode cells)) (fromIntegral gz * cellSize) LeaveCrypt "Way out"]
    grid = V.fromList [ map snd (column cells (x, z)) | z <- [0 .. gridSize - 1], x <- [0 .. gridSize - 1] ]
    -- Every cell of a column, lowest first.
    stack x z | x < 0 || z < 0 || x >= gridSize || z >= gridSize = []
              | otherwise = V.unsafeIndex grid (z * gridSize + x)
    here x z = stack (ffloor (x / cellSize)) (ffloor (z / cellSize))
    standing x y z = case here x z of
      [] -> Nothing
      cs@(lowest : _) -> Just (last (lowest : [ c | c <- cs, floorIn c x z <= y + climb ]))
    -- The cell of a column that is open a metre above another's floor.
    level c (x, z) = listToMaybe [ q | q <- stack x z, let y = cFloor c + 1, floorIn q (mid x) (mid z) <= y, y <= cCeil q ]
    centreOf n@(x, z, _) = (mid x, maybe 0 cFloor (M.lookup n cells), mid z)
    beside (dx, dz) (x, y, z) = (x + dx, y, z + dz)

    -- The way out is set into the near wall of the first room.
    gateNode@(gx, gz, _) = case plRooms pl of
      ((_, Chamber x z k w _) : _) -> (x + w `div` 2, z, k)
      [] -> plStart pl
    gate = case M.lookup gateNode cells of
      Just c -> let x0 = mid gx - 1.25; x1 = mid gx + 1.25; z = fromIntegral gz * cellSize + 0.03; y = cFloor c
                in quad TPortal (Vtx x0 y z 0.1 63.9 0.8) (Vtx x1 y z 63.9 63.9 0.8)
                                (Vtx x1 (y + 2.7) z 63.9 0.1 0.8) (Vtx x0 (y + 2.7) z 0.1 0.1 0.8)
      Nothing -> []

    solidBy c = maybe True (const False) . level c
    torches =
      [ (mid x + fromIntegral ox * 1.05, cFloor c + 1.9, mid z + fromIntegral oz * 1.05)
      | (n@(x, z, k), c) <- M.toList cells
      , let odds = if cRoom c < 0 then 0.1 else 0.13
      , hash (seed + 11 + 1000 * k) x z < odds, n /= gateNode, cStairs c == Nothing
      , (ox, oz) <- take 1 [ o | o@(dx, dz) <- around (0, 0), solidBy c (x + dx, z + dz) ] ]

    -- Baked light: falloff from every torch with a clear line to the point.
    -- Torches are looked up by the square of the ground they stand on, as wide
    -- as their light reaches, and kept in order.
    lightAt x y z = min 1.25 (0.52 + sum
      [ 0.9 * k * k | (_, (tx, ty, tz)) <- M.findWithDefault [] (ffloor (x / torchReach), ffloor (z / torchReach)) torchesNear
      , let d2 = (tx - x) ^ (2 :: Int) + (ty - y) ^ (2 :: Int) + (tz - z) ^ (2 :: Int), d2 < 72
      , let k = 1 - sqrt d2 / torchReach, clear (x, y, z) (tx, ty, tz) ])
    torchReach = 8.5
    torchesNear = M.map (sortOn fst) (M.fromListWith (++)
      [ ((ffloor (x / torchReach) + i, ffloor (z / torchReach) + j), [t]) | t@(_, (x, _, z)) <- zip [0 :: Int ..] torches, i <- [-1 .. 1], j <- [-1 .. 1] ])
    clear (x, y, z) (tx, ty, tz) = and [ lit (x + (tx - x) * t) (y + (ty - y) * t) (z + (tz - z) * t) | i <- [0 .. 7 :: Int], let t = fromIntegral i / 8 ]
    -- Light is stopped by walls and the rock between storeys. It bends a
    -- little round steps and lintels, whose shadows would be too coarse.
    lit x y z = case here x z of
      [] -> False
      cs@(lowest : _) -> y > floorIn lowest x z - 1 && y < cCeil (last cs) + 1 && and [ y <= cCeil a || y >= floorIn b x z | (a, b) <- zip cs (drop 1 cs) ]

    cellTris ((cx, cz, _), c) = ground ++ ceilQ ++ concat [ side o | o <- around (0, 0) ]
      where
        x0 = fromIntegral cx * cellSize; z0 = fromIntegral cz * cellSize
        x1 = x0 + cellSize; z1 = z0 + cellSize
        inset x z = (x + (mid cx - x) * 0.08, z + (mid cz - z) * 0.08)
        vtx x y z u v dim = let (lx, lz) = inset x z in Vtx x y z u v (dim * lightAt lx y lz)
        flat t y dim = quad t (vtx x0 y z0 0 0 dim) (vtx x1 y z0 64 0 dim) (vtx x1 y z1 64 64 dim) (vtx x0 y z1 0 64 dim)
        ground = maybe (flat TFlagstone (cFloor c) 0.95) steps (cStairs c)
        ceilQ = flat TVault (cCeil c) 0.8
        wallTex = if hash (seed + 12) (cRoom c + 1) 0 > 0.55 || cRoom c < 0 && hash (seed + 13) cx cz > 0.7 then TBrickMoss else TBrick
        -- Each step's top, and the front of the next. The front of the first
        -- belongs to the cell below, as any other rise in the floor does.
        steps (dx, dz) = concat
          [ quad TFlagstone (at 0 i y 0.95) (at 1 i y 0.95) (at 1 (i + 1) y 0.95) (at 0 (i + 1) y 0.95)
            ++ (if i + 1 < treads then quad wallTex (front 0 y) (front 1 y) (front 1 (treadTop (i + 1))) (front 0 (treadTop (i + 1))) else [])
          | i <- [0 .. treads - 1], let y = treadTop i, let front a h = let Vtx x h' z u _ l = at a (i + 1) h 0.75 in Vtx x h' z u (64 - (h - y) * 25.6) l ]
          where
            at a i h dim =
              let s = (fromIntegral i / fromIntegral treads - 0.5) * cellSize; r = (a - 0.5) * cellSize
              in vtx (mid cx + fromIntegral dx * s - fromIntegral dz * r) (cFloor c + h) (mid cz + fromIntegral dz * s + fromIntegral dx * r)
                     (64 * a) (64 * fromIntegral i / fromIntegral treads) dim
        -- Wall wherever this cell is open and nothing beyond its edge is. Along
        -- the side of stairs that is worked out for each step.
        side (dx, dz) = concat
          [ gaps (floorIn c (mx - ox) (mz - oz)) [ (floorIn q (mx + ox) (mz + oz), cCeil q) | q <- beyond ]
          | i <- [0 .. pieces - 1]
          , let part k = fromIntegral k / fromIntegral pieces
          , let (px, pz) = point (part i); (qx, qz) = point (part (i + 1)); mx = (px + qx) / 2; mz = (pz + qz) / 2
          , let wall lo hi = quad wallTex (vtx px lo pz (64 * part i) (v lo) dim) (vtx qx lo qz (64 * part (i + 1)) (v lo) dim)
                                          (vtx qx hi qz (64 * part (i + 1)) (v hi) dim) (vtx px hi pz (64 * part i) (v hi) dim)
          , let halves lo hi = let m = (lo + hi) / 2 in if hi - lo > 5.2 then halves lo m ++ halves m hi else wall lo m ++ wall m hi
          , let panel lo hi | lo >= hi = []
                            | hi - lo > 3 || null beyond = halves lo hi
                            | otherwise = wall lo hi
          , let gaps lo [] = panel lo (cCeil c)
                gaps lo ((a, b) : more) | b <= lo = gaps lo more
                                        | otherwise = panel lo (min a (cCeil c)) ++ gaps (max lo b) more ]
          where
            beyond = stack (cx + dx) (cz + dz)
            pieces = if or [ sx * dx + sz * dz == 0 | q <- c : beyond, Just (sx, sz) <- [cStairs q] ] then treads else 1 :: Int
            ox = 0.01 * fromIntegral dx; oz = 0.01 * fromIntegral dz
            dim = if dx /= 0 then 0.86 else 1
            (ax, az, bx, bz) | dx > 0 = (x1, z0, x1, z1) | dx < 0 = (x0, z1, x0, z0)
                             | dz > 0 = (x1, z1, x0, z1) | otherwise = (x0, z0, x1, z0)
            point t = (ax + (bx - ax) * t, az + (bz - az) * t)
            v y = 64 - (y - cFloor c) * 25.6

    doors =
      [ Door (mid x) (cFloor c) (mid z) (cellSize / 2) (cCeil c - cFloor c) spansX
      | ((x, z, k), c) <- M.toList cells, cRoom c < 0, cStairs c == Nothing, hash (seed + 14 + 1000 * k) x z < 0.7
      , spansX <- [True, False]
      , let (jambs, ways) = if spansX then ([(x - 1, z), (x + 1, z)], [(x, z - 1), (x, z + 1)])
                                      else ([(x, z - 1), (x, z + 1)], [(x - 1, z), (x + 1, z)])
      , all (solidBy c) jambs
      , length [ () | w <- ways, Just n <- [level c w], cRoom n >= 0 ] == 1
      , not (any (solidBy c) ways) ]

    otherRooms = [ r | r@(i, _) <- plRooms pl, i /= 0 ]
    spots (i, Chamber x z k0 w d) k n =
      take n [ centreOf (cx, cz, k0) | j <- [0 .. 40]
             , let cx = x + hashI w (seed + k) i j, let cz = z + hashI d (seed + k + 1) i j
             , Just c <- [M.lookup (cx, cz, k0) cells], cRoom c == i, (cx, cz, k0) /= plBoss pl ]
    -- The goal's creature is always first in the list.
    keeper = case goal of Story -> LLich; Slay l -> l; Fetch -> LGhoul; Rescue l -> l; Deliver _ -> LGhoul
    spawns = (keeper, centreOf (plBoss pl)) : residents ++ extras
    residents = concat
      [ zipWith (\j q -> (haunt i j (kind (hash (seed + 15) i j)), q)) [0 ..] (spots r 20 (1 + hashI (3 + tier `div` 4) (seed + 16) i 0))
      | r@(i, _) <- otherRooms ]
    kind h | h < 0.4 - harder = LRat | h < 0.75 - harder = LSkeleton | h < 1.28 - harder = LGhoul | otherwise = LLich
    -- From the second tier, wraiths take the place of some of the others, and
    -- from the third, ironbound do too.
    haunt i j l | tier >= 2 && hash (seed + 21) i j < 0.08 + 0.012 * fromIntegral tier = LWraith
                | tier >= 3 && hash (seed + 24) i j < 0.05 + 0.01 * fromIntegral tier = LIronbound
                | otherwise = l
    -- Mimics wait in some rooms; from the fourth tier, one room (later two)
    -- holds a gravecaller with servants to raise.
    extras = mimics ++ callers
    callers = [ s | (n, r) <- zip [0 ..] callerRooms, s <- zip [LCaller, LSkeleton, if n == (0 :: Int) then LGhoul else LSkeleton] (vacant residents r 50) ]
    mimics = [ (LMimic, q) | r@(i, _) <- otherRooms, hash (seed + 23) i 0 < 0.15, q <- take 1 (vacant (residents ++ callers) r 60) ]
    callerRooms = take (if tier >= 8 then 2 else if tier >= 4 then 1 else 0) (sortOn (\(i, _) -> hash (seed + 22) i 0) otherRooms)
    vacant taken r k = nub [ s | s <- spots r k 41, s `notElem` map snd taken ]
    harder = 0.035 * fromIntegral tier
    loot = [ (LootRelic, beside (0.9, 0.9) (centreOf (plBoss pl))) | goal `elem` [Story, Fetch] ] ++ concat
      [ [ (if hash (seed + 17) i j < 0.3 then LootPotion else LootGold ((5 + hashI 40 (seed + 18) i j) * (4 + tier) `div` 4), beside (0.6, -0.6) q)
        | (j, q) <- zip [0 ..] (spots r 30 (hashI 3 (seed + 19) i 0)) ]
      | r@(i, _) <- otherRooms ]
