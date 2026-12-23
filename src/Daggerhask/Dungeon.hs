-- | Generates a multi-level crypt: rooms on a jittered lattice joined by a
-- spanning tree of corridors (plus some loops), with stairs between heights.
module Daggerhask.Dungeon
  ( CryptSpec (..), Goal (..), Cell (..), Plan (..), plan, buildCrypt, cellSize, maxStep, reachable
  ) where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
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

data Cell = Cell { cFloor, cCeil :: !Float, cRoom :: !Int } -- ^ room -1 is a corridor
  deriving (Eq, Show)

-- | Corner cell, width and depth.
data Room = Room !Int !Int !Int !Int

data Plan = Plan
  { plCells :: M.Map (Int, Int) Cell
  , plStart, plBoss :: (Int, Int)   -- ^ centre cells of the first and furthest rooms
  , plRooms :: [(Int, Room)]
  }

cellSize, maxStep :: Float
cellSize = 2.5
maxStep = 0.5

slots, slotSize, gridSize :: Int
slots = 4
slotSize = 11
gridSize = slots * slotSize

around :: (Int, Int) -> [(Int, Int)]
around (x, z) = [(x + 1, z), (x - 1, z), (x, z + 1), (x, z - 1)]

-- | Cells reachable from a cell, with their walking distance.
reachable :: M.Map (Int, Int) Cell -> (Int, Int) -> M.Map (Int, Int) Int
reachable cells start = go (M.singleton start 0) [start]
  where
    go seen [] = seen
    go seen frontier =
      let next = S.toList (S.fromList
            [ n | c <- frontier, n <- around c, M.member n cells, M.notMember n seen, climbable c n ])
          d = 1 + maximum (map (seen M.!) frontier)
      in go (foldr (\n -> M.insert n d) seen next) next
    climbable a b = abs (cFloor (cells M.! a) - cFloor (cells M.! b)) <= maxStep + 1e-3

plan :: Int -> Plan
plan seed = Plan cells start boss rooms
  where
    rooms = [ (b * slots + a, room a b) | b <- [0 .. slots - 1], a <- [0 .. slots - 1] ]
    rnd n k i = hashI n (seed * 31 + k) i 7
    room a b =
      let i = b * slots + a
          w = 4 + rnd 5 1 i; d = 4 + rnd 5 2 i
      in Room (a * slotSize + 1 + rnd (slotSize - 1 - w) 3 i) (b * slotSize + 1 + rnd (slotSize - 1 - d) 4 i) w d
    roomMap = M.fromList rooms
    centre i = let Room x z w d = roomMap M.! i in (x + w `div` 2, z + d `div` 2)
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
    pillar i (Room x z w d) (cx, cz) =
      w >= 7 && d >= 7 && (cx - x) `mod` 3 == 1 && (cz - z) `mod` 3 == 1 && (cx, cz) `notElem` concatMap corridor links
        && (cx, cz) /= centre i
    roomCells = M.fromList
      [ ((x, z), i) | (i, r@(Room x0 z0 w d)) <- rooms, x <- [x0 .. x0 + w - 1], z <- [z0 .. z0 + d - 1]
      , not (pillar i r (x, z)) ]
    owner = M.union roomCells (M.fromList [ (c, -1) | l <- links, c <- corridor l ])
    wanted i = if i == 0 then 0 else fromIntegral (rnd 9 7 i - 6) * maxStep * 1.5 :: Float
    -- Lower floors until no step between neighbours exceeds 'maxStep'.
    floors = settle (M.map (\i -> if i < 0 then 99 else wanted i) owner)
    settle m =
      let m' = M.mapWithKey (\c h -> minimum (h : [ q + maxStep | n <- around c, Just q <- [M.lookup n m] ])) m
      in if m' == m then m else settle m'
    cells = M.mapWithKey (\c i -> let f = floors M.! c in Cell f (f + height i) i) owner
    height i = if i < 0 then 2.9 else 3.6 + 0.5 * fromIntegral (rnd 4 8 i)
    start = centre 0
    dist = reachable cells start
    boss = snd (maximum [ (M.findWithDefault 0 c dist, c) | (i, _) <- rooms, i /= 0, let c = centre i ])

buildCrypt :: CryptSpec -> Level
buildCrypt (CryptSpec seed tier goal) = Level
  { lvArea = Crypt
  , lvChunksNear = \_ _ _ -> chunks
  , lvFloor = \x _ z -> floorAt x z
  , lvCeil = \x _ z -> maybe 3 cCeil (at x z)
  , lvSolid = \x _ z -> maybe True (const False) (at x z)
  , lvDeep = \_ _ -> False
  , lvObstacles = \_ _ -> []
  , lvPropsNear = \_ _ _ -> props
  , lvPortals = portals
  , lvPortalsNear = \_ _ -> portals
  , lvDoors = V.fromList doors
  , lvSpawns = [ (l, stand x z) | (l, x, z) <- spawns ]
  , lvLoot = [ (l, stand x z) | (l, x, z) <- loot ]
  , lvStart = (stand (mid gx) (mid gz), 0)
  , lvCell = cellSize
  , lvMapCell = \x z -> case look x z of
      Nothing -> 0
      Just c | cRoom c < 0 -> col Tan 8
             | otherwise -> col Tan (11 + cFloor c * 0.5)
  }
  where
    pl = plan seed
    cells = plCells pl
    chunks = V.toList (mkChunks (4 * cellSize) (concatMap cellTris (M.toList cells) ++ gate))
    props = [ Prop (STorch 0) x (y - 0.5) z 0.5 1 | (x, y, z) <- torches ]
    portals = [Portal (mid gx) (floorAt (mid gx) (mid gz)) (fromIntegral gz * cellSize) LeaveCrypt "Way out"]
    grid = V.fromList [ M.lookup (x, z) cells | z <- [0 .. gridSize - 1], x <- [0 .. gridSize - 1] ]
    look x z | x < 0 || z < 0 || x >= gridSize || z >= gridSize = Nothing
             | otherwise = V.unsafeIndex grid (z * gridSize + x)
    at x z = look (ffloor (x / cellSize)) (ffloor (z / cellSize))
    floorAt x z = maybe 0 cFloor (at x z)
    stand x z = (x, floorAt x z, z)
    mid i = (fromIntegral i + 0.5) * cellSize :: Float
    (bossX, bossZ) = plBoss pl

    -- The way out is set into the near wall of the first room.
    (gx, gz) = case plRooms pl of
      ((_, Room x z w _) : _) -> (x + w `div` 2, z)
      [] -> plStart pl
    gate = case look gx gz of
      Just c -> let x0 = mid gx - 1.25; x1 = mid gx + 1.25; z = fromIntegral gz * cellSize + 0.03; y = cFloor c
                in quad TPortal (Vtx x0 y z 0.1 63.9 0.8) (Vtx x1 y z 63.9 63.9 0.8)
                                (Vtx x1 (y + 2.7) z 63.9 0.1 0.8) (Vtx x0 (y + 2.7) z 0.1 0.1 0.8)
      Nothing -> []

    solidAt = maybe True (const False) . uncurry look
    torches =
      [ (mid x + fromIntegral ox * 1.05, cFloor c + 1.9, mid z + fromIntegral oz * 1.05)
      | ((x, z), c) <- M.toList cells
      , let odds = if cRoom c < 0 then 0.1 else 0.13
      , hash (seed + 11) x z < odds, (x, z) /= (gx, gz)
      , (ox, oz) <- take 1 [ o | o@(dx, dz) <- around (0, 0), solidAt (x + dx, z + dz) ] ]

    -- Baked light: falloff from every torch with a clear line to the point.
    lightAt x y z = min 1.25 (0.52 + sum
      [ 0.9 * k * k | (tx, ty, tz) <- torches
      , let d2 = (tx - x) ^ (2 :: Int) + (ty - y) ^ (2 :: Int) + (tz - z) ^ (2 :: Int), d2 < 72
      , let k = 1 - sqrt d2 / 8.5, clear x z tx tz ])
    clear x z tx tz = and [ maybe False (const True) (at (x + (tx - x) * t) (z + (tz - z) * t)) | i <- [0 .. 7 :: Int], let t = fromIntegral i / 8 ]

    cellTris ((cx, cz), c) = floorQ ++ ceilQ ++ concat [ side o | o <- around (0, 0) ]
      where
        x0 = fromIntegral cx * cellSize; z0 = fromIntegral cz * cellSize
        x1 = x0 + cellSize; z1 = z0 + cellSize
        inset x z = (x + (mid cx - x) * 0.08, z + (mid cz - z) * 0.08)
        vtx x y z u v dim = let (lx, lz) = inset x z in Vtx x y z u v (dim * lightAt lx y lz)
        flat t y dim = quad t (vtx x0 y z0 0 0 dim) (vtx x1 y z0 64 0 dim) (vtx x1 y z1 64 64 dim) (vtx x0 y z1 0 64 dim)
        floorQ = flat TFlagstone (cFloor c) 0.95
        ceilQ = flat TVault (cCeil c) 0.8
        wallTex = if hash (seed + 12) (cRoom c + 1) 0 > 0.55 || cRoom c < 0 && hash (seed + 13) cx cz > 0.7 then TBrickMoss else TBrick
        side (dx, dz) = case look (cx + dx) (cz + dz) of
          Nothing -> strips (cFloor c) (cCeil c)
          Just n -> (if cFloor n > cFloor c then wall (cFloor c) (cFloor n) else [])
                 ++ (if cCeil n < cCeil c then wall (cCeil n) (cCeil c) else [])
          where
            dim = if dx /= 0 then 0.86 else 1
            (ax, az, bx, bz) | dx > 0 = (x1, z0, x1, z1) | dx < 0 = (x0, z1, x0, z0)
                             | dz > 0 = (x1, z1, x0, z1) | otherwise = (x0, z0, x1, z0)
            strips lo hi = let m = (lo + hi) / 2 in wall lo m ++ wall m hi
            wall lo hi =
              let v y = 64 - (y - cFloor c) * 25.6
              in quad wallTex (vtx ax lo az 0 (v lo) dim) (vtx bx lo bz 64 (v lo) dim)
                              (vtx bx hi bz 64 (v hi) dim) (vtx ax hi az 0 (v hi) dim)

    doors =
      [ Door (mid x) (cFloor c) (mid z) (cellSize / 2) (cCeil c - cFloor c) spansX
      | ((x, z), c) <- M.toList cells, cRoom c < 0, hash (seed + 14) x z < 0.7
      , spansX <- [True, False]
      , let (jambs, ways) = if spansX then ([(x - 1, z), (x + 1, z)], [(x, z - 1), (x, z + 1)])
                                      else ([(x, z - 1), (x, z + 1)], [(x - 1, z), (x + 1, z)])
      , all solidAt jambs
      , length [ () | w <- ways, Just n <- [uncurry look w], cRoom n >= 0 ] == 1
      , not (any solidAt ways) ]

    otherRooms = [ r | r@(i, _) <- plRooms pl, i /= 0 ]
    spots (i, Room x z w d) k n =
      take n [ (mid cx, mid cz) | j <- [0 .. 40]
             , let cx = x + hashI w (seed + k) i j, let cz = z + hashI d (seed + k + 1) i j
             , Just c <- [look cx cz], cRoom c == i, (cx, cz) /= (bossX, bossZ) ]
    -- The goal's creature is always first in the list.
    keeper = case goal of Story -> LLich; Slay l -> l; Fetch -> LGhoul; Rescue l -> l; Deliver _ -> LGhoul
    spawns = (keeper, mid bossX, mid bossZ) : residents ++ extras
    residents = concat
      [ zipWith (\j (x, z) -> (haunt i j (kind (hash (seed + 15) i j)), x, z)) [0 ..] (spots r 20 (1 + hashI (3 + tier `div` 4) (seed + 16) i 0))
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
    callers = [ (l, x, z) | (n, r) <- zip [0 ..] callerRooms, (l, (x, z)) <- zip [LCaller, LSkeleton, if n == (0 :: Int) then LGhoul else LSkeleton] (vacant residents r 50) ]
    mimics = [ (LMimic, x, z) | r@(i, _) <- otherRooms, hash (seed + 23) i 0 < 0.15, (x, z) <- take 1 (vacant (residents ++ callers) r 60) ]
    callerRooms = take (if tier >= 8 then 2 else if tier >= 4 then 1 else 0) (sortOn (\(i, _) -> hash (seed + 22) i 0) otherRooms)
    vacant taken r k = nub [ s | s <- spots r k 41, s `notElem` [ (x, z) | (_, x, z) <- taken ] ]
    harder = 0.035 * fromIntegral tier
    loot = [ (LootRelic, mid bossX + 0.9, mid bossZ + 0.9) | goal `elem` [Story, Fetch] ] ++ concat
      [ [ (if hash (seed + 17) i j < 0.3 then LootPotion else LootGold ((5 + hashI 40 (seed + 18) i j) * (4 + tier) `div` 4), x + 0.6, z - 0.6)
        | (j, (x, z)) <- zip [0 ..] (spots r 30 (hashI 3 (seed + 19) i 0)) ]
      | r@(i, _) <- otherRooms ]
