-- | Crypts: a generator, and the building of a level from any plan. Each storey
-- has rooms on a jittered lattice joined by a spanning tree of corridors (plus
-- some loops), and stairs go down from every storey to the next. Some rooms are
-- halls, open to the storey above, whose passages cross them on bridges.
-- Portcullises shut off some of the way, with levers on the near side, and small
-- vaults lie behind secret doors. Water lies in some of the lower rooms, and in
-- dips in the way that are as good as shut until a lever drains them.
module Daggerhask.Dungeon
  ( CryptSpec (..), Goal (..), Node, Cell (..), Chamber (..), Plan (..), Barrier (..), Vault (..), plan, cryptPlan, storeysFor, buildCrypt, buildPlan
  , cellSize, flightRise, reachable, nextTo, nodeAt
  ) where

import Data.List (delete, minimumBy, nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Vector as V

import Daggerhask.Noise
import Daggerhask.Palette
import Daggerhask.Sprites
import Daggerhask.Texture (Tex (..), Theme (..), Dressing (..), dressing)
import Daggerhask.World

-- | What waits in the deepest room.
data Goal = Story | Slay !Look | Fetch | Rescue !Look
  | Deliver !Int  -- ^ nothing: the job is to carry something to a settlement
  deriving (Eq, Show, Read)

-- | Everything a crypt is generated from. Tier 0 is the story's crypt.
data CryptSpec = CryptSpec { csSeed, csTier :: !Int, csGoal :: !Goal, csTheme :: !Theme } deriving (Eq, Show, Read)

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
  , plBarriers :: [Barrier]   -- ^ in an order that they can be opened in
  , plVaults :: [Vault]
  , plPools :: [(Float, [Node])]   -- ^ shallow ones: the height of the water and the cells it covers
  , plTraps :: [Node]   -- ^ corridor cells fit for one, well apart, the likeliest first
  }

-- | A corridor cell with a portcullis, or with deep water in a dip in the floor,
-- and the cell with its lever, which is on the wall that way. No part of the
-- crypt beyond it can be got to otherwise.
data Barrier = Barrier { baNode, baLever :: !Node, baSide :: !(Int, Int), baFlooded :: !Bool } deriving (Eq, Show)

-- | The cell behind a secret door, the way into the wall there, and every cell
-- that is hidden, that one included.
data Vault = Vault { vaDoor :: !Node, vaInto :: !(Int, Int), vaCells :: [Node] } deriving (Eq, Show)

-- | The highest step between flat cells is 'maxStep'.
cellSize, maxStep :: Float
cellSize = 2.5
maxStep = 0.5

-- | Steps in a cell full of stairs, and how far they rise altogether.
treads :: Int
treads = 5

flightRise :: Float
flightRise = 1.5

-- | From one storey to the next.
storeyRise :: Float
storeyRise = fromIntegral flights * flightRise

-- | Cells in a run of stairs.
flights :: Int
flights = 3

slots, slotSize, gridSize, maxStoreys :: Int
slots = 3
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

-- | How many storeys a crypt has. The entrance is on the highest.
storeysFor :: Int -> Int
storeysFor tier | tier >= 8 = 4 | tier >= 4 = 3 | otherwise = 2

cryptPlan :: CryptSpec -> Plan
cryptPlan (CryptSpec seed tier _ theme) = layOut (if theme == Drowned then 0.7 else poolOdds) seed (storeysFor tier)

-- | Lay out a crypt with some number of storeys, from two up to 'maxStoreys'.
-- Now and then there is no room for the stairs, or something is in the way of
-- the entrance, and then it is laid out afresh.
plan :: Int -> Int -> Plan
plan = layOut poolOdds

-- | How likely a room is to have a pool in it, if one would fit.
poolOdds :: Float
poolOdds = 0.28

layOut :: Float -> Int -> Int -> Plan
layOut wetness seed storeys = go 0
  where go n = fromMaybe (go (n + 1)) (attempt wetness (seed + 1000003 * n) storeys)

-- | A run of stairs: the cell at its foot, which is the first with steps in it,
-- and the way they climb.
data Run = Run !Node !(Int, Int)

runCells :: Run -> [Node]
runCells (Run (x, z, k) (dx, dz)) = [ (x + i * dx, z + i * dz, k) | i <- [0 .. flights - 1] ]

-- | The cells at either end of some stairs, below and above.
landings :: Run -> (Node, Node)
landings (Run (x, z, k) (dx, dz)) = ((x - dx, z - dz, k), (x + flights * dx, z + flights * dz, k + 1))

attempt :: Float -> Int -> Int -> Maybe Plan
attempt wetness seed storeys
  | M.size dist == M.size cells && gateShut && M.findWithDefault 0 boss dist >= 20 = Just (Plan dipped start boss (M.toList rooms) barriers vaults pools traps)
  | otherwise = Nothing
  where
    rnd n k i = hashI n (seed * 31 + k) i 7
    top = storeys - 1
    base k = storeyRise * fromIntegral (k - top)

    -- Rooms are numbered from the first, on the highest storey, downwards. The
    -- first is in the nearest row, where the way out is.
    first = rnd slots 1 0
    rooms = M.fromList (zip [0 ..] [ chamber k a | k <- [top, top - 1 .. 0], a <- taken k ])
    taken k = let a0 = [ first | k == top ]
              in a0 ++ take ((12 + 2 * storeys) `div` storeys - length a0) (sortOn (\a -> hash (seed * 31 + 2) a k) [ a | a <- [0 .. slots * slots - 1], a `notElem` a0 ])
    chamber k a =
      let n = k * slots * slots + a
          w = 4 + rnd 5 3 n; d = 4 + rnd 5 4 n
      in Chamber (a `mod` slots * slotSize + 1 + rnd (slotSize - 1 - w) 5 n) (a `div` slots * slotSize + 1 + rnd (slotSize - 1 - d) 6 n) k w d
    storeyOf i = let Chamber _ _ k _ _ = rooms M.! i in k
    centre i = let Chamber x z _ w d = rooms M.! i in (x + w `div` 2, z + d `div` 2)

    -- Every storey's rooms are joined to the nearest others, with some loops.
    links = concat [ let t = tree (take 1 is) (drop 1 is) in t ++ loops is t | k <- [0 .. top], let is = filter ((== k) . storeyOf) (M.keys rooms) ]
    tree _ [] = []
    tree joined left = let (i, j) = minimumBy (comparing (uncurry gap)) [ (a, b) | a <- joined, b <- left ] in (i, j) : tree (j : joined) (delete j left)
    loops is t = [ (i, j) | i <- is, j <- is, i < j, (i, j) `notElem` t, (j, i) `notElem` t, gap i j <= 18, rnd 4 7 (i * 64 + j) == 0 ]
    gap i j = apart (centre i) (centre j)
    apart (x, z) (x', z') = abs (x - x') + abs (z - z')
    corridor (i, j) =
      let (x0, z0) = centre i; (x1, z1) = centre j
      in [ (x, z0, storeyOf i) | x <- [min x0 x1 .. max x0 x1] ] ++ [ (x1, z, storeyOf i) | z <- [min z0 z1 .. max z0 z1] ]
    passages = S.fromList (concatMap corridor links)
    pillar i (Chamber x z k w d) (cx, cz) =
      w >= 7 && d >= 7 && (cx - x) `mod` 3 == 1 && (cz - z) `mod` 3 == 1 && S.notMember (cx, cz, k) passages && (cx, cz) /= centre i
        && (i > 0 || cx /= x + w `div` 2)  -- nor right in front of the way out
    -- Whose each cell is, apart from the stairs: a room's, or -1.
    owner = M.union
      (M.fromList [ ((x, z, k), i) | (i, r@(Chamber x0 z0 k w d)) <- M.toList rooms, x <- [x0 .. x0 + w - 1], z <- [z0 .. z0 + d - 1], not (pillar i r (x, z)) ])
      (M.fromSet (const (-1)) passages)

    -- One or two ways down from every storey, the first of them far from where
    -- one comes in. Stairs need the space of both storeys to themselves.
    stairs = descend top (centre 0) S.empty
    descend 0 _ _ = []
    descend k from used = case ways used of
      [] -> []
      cs -> let one = among 8 (take (max 1 (length cs `div` 3)) (sortOn (negate . apart from . flat . snd . landings) cs))
                used' = S.union used (space one)
                two = [ among 9 more | rnd 2 10 k == 0, let more = filter ((>= 8) . apart (foot one) . foot) (ways used'), not (null more) ]
            in one : two ++ descend (k - 1) (foot one) (S.unions (used' : map space two))
      where
        among salt xs = xs !! rnd (length xs) salt k
        ways busy = [ run | ((x, z, j), _) <- M.toList owner, j == k - 1, (dx, dz) <- around (0, 0), let run = Run (x + dx, z + dz, j) (dx, dz)
                          , M.member (snd (landings run)) owner, all (\n -> M.notMember n owner && S.notMember n busy) (S.toList (space run)) ]
    foot = flat . fst . landings
    flat (x, z, _) = (x, z)
    space run = S.fromList [ (x, z, j) | (x, z, k) <- runCells run, j <- [k, k + 1] ]

    -- Every floor is a little below the usual height of its storey, or at it.
    -- Lower them until no step is too high. Stairs meet the floor at both ends,
    -- as a step there on top of their own would be too much for monsters.
    sunk = settle (M.union (M.map (\i -> if i <= 0 then 0 else -0.5 * fromIntegral (rnd 4 11 i)) owner) (M.fromList [ (n, 0) | run <- stairs, n <- runCells run ]))
    settle m = let m' = M.mapWithKey (\n h -> minimum (h : [ m M.! q + s | (q, s) <- M.findWithDefault [] n steps ])) m in if m' == m then m else settle m'
    steps = M.fromListWith (++) ([ ((x, z, k), [(q, maxStep)]) | (x, z, k) <- M.keys owner, (x', z') <- around (x, z), let q = (x', z', k), M.member q owner ]
      ++ concat [ [(a, [(b, 0)]), (b, [(a, 0)])] | run <- stairs, let (lo, hi) = landings run; ns = runCells run, (a, b) <- zip (lo : ns) (ns ++ [hi]) ])
    floorOf n@(_, _, k) = base k + sunk M.! n + M.findWithDefault 0 n climbed
    climbed = M.fromList [ (n, flightRise * i) | run <- stairs, (n, i) <- zip (runCells run) [0 ..] ]

    -- As high as a cell can go for what is over it, from some storey upwards.
    under j (x, z, _) = listToMaybe [ floorOf q - 0.4 | k <- [j .. top], let q = (x, z, k), M.member q sunk ]
    cellsOf = M.fromListWith (++) [ (i, [n]) | (n, i) <- M.toList owner, i >= 0 ]
    -- Halls, and how high they are.
    halls = M.fromList [ (i, minimum (base (k + 1) + 3.6 : mapMaybe (under (k + 2)) ns))
                       | (i, Chamber _ _ k w d) <- M.toList rooms, k < top, w >= 5, d >= 5, rnd 3 12 i > 0
                       , let ns = cellsOf M.! i, 2 * length [ () | (x, z, _) <- ns, M.notMember (x, z, k + 1) sunk ] >= length ns ]
    ceilings = M.mapWithKey (\i ns -> let Chamber _ _ k _ _ = rooms M.! i in lowest (mapMaybe (under (k + 1)) ns)) cellsOf
    lowest ys = if null ys then 1000 else minimum ys
    ceilOf n@(x, z, k) i f
      | i < 0 = case M.lookup (x, z, k - 1) owner >>= (`M.lookup` halls) of
          Just roof -> roof
          Nothing -> clear (f + 2.9)
      | Just roof <- M.lookup i halls = clear roof
      | otherwise = min (ceilings M.! i) (f + 3.6 + 0.5 * fromIntegral (rnd 4 13 i))
      where clear y = maybe y (min y) (under (k + 1) n)

    laid = M.union
      (M.mapWithKey (\n i -> let f = floorOf n in Cell f (ceilOf n i f) i Nothing) owner)
      (M.fromList [ (n, Cell (floorOf n) roof (-1) (Just d)) | run@(Run (_, _, k) d) <- stairs, let ns = runCells run
                  , let roof = minimum (base (k + 1) + sunk M.! last ns + 2.9 : mapMaybe (under (k + 2)) ns), n <- ns ])
    node i = let (x, z) = centre i in (x, z, storeyOf i)
    start = node 0
    dist = reachable cells start
    boss = snd (maximum [ (M.findWithDefault 0 c dist, c) | i <- M.keys rooms, i /= 0, storeyOf i == 0, let c = node i ])

    -- Vaults are dug out of whatever rock is left beside a room, at most one on
    -- a storey, with rock all round but for the way in.
    (cells, vaults) = foldl dig (laid, []) [ k | k <- [top, top - 1 .. 0], rnd 10 14 k < 6 ]
    dig (cs, vs) k = case [ v | j <- [0 .. 80], let v = vaultAt k j, fits cs v ] of
      v : _ -> (foldr (\n -> M.insert n (Cell (floorBy v) (floorBy v + 2.9) (if n == vaDoor v then -1 else M.size rooms + k) Nothing)) cs (vaCells v), v : vs)
      [] -> (cs, vs)
    hosts = V.fromList [ n | (n, i) <- M.toList owner, i >= 0, n /= gateOf (rooms M.! 0) ]
    vaultAt k j =
      let pick n salt = hashI n (seed * 31 + salt) j k
          mine = V.filter (\(_, _, k') -> k' == k) hosts
          (x, z, _) = mine V.! pick (V.length mine) 15
          (dx, dz) = around (0, 0) !! pick 4 16
          wide = 2 + pick 2 17; off = pick wide 18
          at a b = (x + a * dx + b * dz, z + a * dz + b * dx, k)
      in Vault (at 1 0) (dx, dz) (at 1 0 : [ at a (b - off) | a <- [2 .. 3 + pick 2 19], b <- [0 .. wide - 1] ])
    hostOf v = let (x, z, k) = vaDoor v; (dx, dz) = vaInto v in (x - dx, z - dz, k)
    floorBy v = cFloor (laid M.! hostOf v)
    fits cs v = and [ min x z >= 1 && max x z < gridSize - 1 && shutAt cs (f - 0.4) (f + 3.3) (x, z) | (x, z, _) <- vaCells v ]
        && and [ shutAt cs (f - 0.1) (f + 3) c | n@(x, z, k) <- vaCells v, c@(a, b) <- around (x, z), (a, b, k) `notElem` vaCells v, n /= vaDoor v || (a, b, k) /= hostOf v ]
      where f = floorBy v
    -- Is a column all rock between two heights?
    shutAt cs lo hi c = null [ () | (_, q) <- column cs c, cFloor q < hi, cCeil q > lo ]

    -- What can be got to from the start with some cells shut, on foot, and by
    -- jumping and falling too.
    onFoot = M.mapWithKey (\n _ -> nextTo cells n) cells
    touching = M.mapWithKey (\(x, z, _) c -> [ n | (dx, dz) <- around (0, 0), (n, q) <- column cells (x + dx, z + dz), min (cCeil c) (cCeil q) - max (cFloor c) (cFloor q) > 0.3 ]) cells
    flood ways shut = go (S.insert start shut) [start]
      where go seen [] = seen S.\\ shut
            go seen (n : ns) = let new = filter (`S.notMember` seen) (M.findWithDefault [] n ways) in go (foldr S.insert seen new) (new ++ ns)

    -- The first portcullis is on the only way to the goal, or failing that to
    -- some other room, and deeper crypts have a second well beyond it.
    barriers = case [ b | goal' <- boss : take 4 (sortOn (\n -> hashNode 20 n) [ node i | i <- M.keys rooms, i > 0, node i /= boss ]), b <- cuts (wayTo goal') goal' ] of
      [] -> []
      (one, near) : _ -> lever near [ n | n <- S.toList near ] one ++ take 1
        [ b | storeys >= 3, S.notMember boss near, (two, near') <- cuts (drop 1 (dropWhile (/= one) (wayTo boss))) boss, away one two > 5, b <- take 1 (lever near' (S.toList (near' S.\\ S.insert one near)) two) ]
    wayTo n = go [n] where go ns@(m : _) | m /= start, q : _ <- [ q | q <- onFoot M.! m, dist M.! q == dist M.! m - 1 ] = go (q : ns)
                           go ns = ns
    -- Cells on a way that shut off its end, with what is left open.
    cuts ns to =
      [ (n, near) | n <- sortOn (hashNode 21) (mapMaybe (\run -> maybe (middling run) Just (middling (filter wet run))) (runsOf ns)), let near = flood touching (S.singleton n), S.notMember to near
      , S.size (flood onFoot (S.singleton n)) == S.size near, length (nub [ i | q <- S.toList near, let i = cRoom (cells M.! q), i >= 0, i < M.size rooms ]) >= 2 ]
    runsOf ns = case break gateable ns of (_, []) -> []; (_, q) -> let (run, more) = span gateable q in run : runsOf more
    middling run = listToMaybe (drop (hashNode' 22 run `mod` max 1 (length run)) run)
    hashNode' salt run = case run of (x, z, k) : _ -> hashI 64 (seed * 31 + salt) (x * 64 + z) k; [] -> 0
    hashNode salt (x, z, k) = hash (seed * 31 + salt) (x * 64 + z) k
    -- A plain corridor cell with rock on both sides.
    gateable n@(x, z, _) = case (M.lookup n cells, M.lookup n touching) of
      (Just c, Just [(x1, z1, _), (x2, z2, _)]) -> cRoom c < 0 && cStairs c == Nothing && cCeil c - cFloor c < 3.1 && n /= start && n `notElem` map vaDoor vaults
                                                     && length (onFoot M.! n) == 2 && (x1 + x2, z1 + z2) == (2 * x, 2 * z)
      _ -> False
    -- Could the floor go down here, a step at a time, and hold water? That takes
    -- three level corridor cells in a row with level ground at both ends, and
    -- solid rock beside and below.
    wet n = hashNode 25 n < 0.6 && case touching M.! n of
      [p, q] -> and [ plainly m | m <- [p, q] ] && and [ shutAt cells (b - 1.4) (b - 0.1) c | (x, z, _) <- [n, p, q], c <- (x, z) : around (x, z) ]
      _ -> False
      where b = cFloor (cells M.! n)
            plainly m = let c = cells M.! m; ms = touching M.! m
                        in cRoom c < 0 && cStairs c == Nothing && length ms == 2 && all ((== b) . cFloor . (cells M.!)) (m : ms) && m /= start && m `notElem` map vaDoor vaults
    dipped = foldr (\(n, d) -> M.adjust (\c -> c { cFloor = cFloor c - d }) n) cells
      (concat [ (baNode b, floodDepth) : [ (m, floodDepth / 2) | m <- touching M.! baNode b ] | b <- barriers, baFlooded b ])

    -- Some rooms stand a little under water, up to where the floor rises.
    pools = take storeys [ pool | (i, ns) <- sortOn (hash (seed * 31 + 26) 0 . fst) (M.toList cellsOf), i > 0, i /= cRoom (cells M.! boss), hash (seed * 31 + 27) i 0 < wetness
                                , let low = minimum (map (cFloor . (cells M.!)) ns), Just pool <- [filled (low + 0.42) (take 1 [ n | n <- ns, cFloor (cells M.! n) == low ])] ]
    filled level ns = let wide = spill (S.fromList ns) ns in if S.size wide >= 6 && S.notMember start wide && and [ fine n (cells M.! n) && held wide n | n <- S.toList wide ] then Just (level, S.toList wide) else Nothing
      where
        spill seen [] = seen
        spill seen (n : more) = let new = [ q | q <- touching M.! n, S.notMember q seen, cFloor (cells M.! q) < level ] in spill (foldr S.insert seen new) (new ++ more)
        -- Not even a crack for it to run out through.
        held wide n@(x, z, _) = and [ S.member q wide || cFloor c >= level || cCeil c <= cFloor (cells M.! n) | (dx, dz) <- around (0, 0), (q, c) <- column cells (x + dx, z + dz) ]
        fine n c = cFloor c >= level - 0.45 && cStairs c == Nothing && cRoom c < M.size rooms && n `notElem` map vaDoor vaults && all ((> 2) . away n) (map baNode barriers)

    -- The lever is somewhere among some of the open cells, or else among them
    -- all, on a wall of a room that is not the first if there is another.
    lever near some n = take 1 [ Barrier n q o (wet n) | qs <- [some, S.toList near], (q, o) <- sortOn (\(q, _) -> (cRoom (cells M.! q) == 0, hashNode 23 q)) (walls qs) ]
    walls qs = [ (q, o) | q@(x, z, _) <- qs, let c = cells M.! q, cRoom c >= 0, cRoom c < M.size rooms, q /= boss, q /= gateOf (rooms M.! 0)
                        , o <- take 1 [ (dx, dz) | (dx, dz) <- around (0, 0), shutAt cells (cFloor c) (cFloor c + 2.2) (x + dx, z + dz) ] ]

    -- There is no way round one, only over it, but there is room to see it
    -- coming: none are near the start, or at the foot or top of stairs.
    traps = spread [ n | n <- sortOn (hashNode 24) (filter gateable (M.keys cells)), M.findWithDefault 0 n dist >= 6, all ((> 2) . away n) fixtures ]
    fixtures = map baNode barriers ++ concatMap snd pools ++ map vaDoor vaults ++ [ n | (n, c) <- M.toList cells, cStairs c /= Nothing ] ++ map (snd . landings) stairs
    away (x, z, k) (x', z', k') = if k == k' then apart (x, z) (x', z') else 1000
    spread ns = case ns of n : more -> n : spread (filter ((>= 5) . away n) more); [] -> []

    -- Nothing may be open where the way out is set into the wall.
    gateShut = let (x, z, _) = gateOf (rooms M.! 0); y = base top + sunk M.! gateOf (rooms M.! 0)
               in null [ () | (_, c) <- column cells (x, z - 1), cFloor c < y + 2.9, cCeil c > y ]

-- | The cell of the first room whose near wall has the way out.
gateOf :: Chamber -> Node
gateOf (Chamber x z k w _) = (x + w `div` 2, z, k)

buildCrypt :: CryptSpec -> Level
buildCrypt spec = buildPlan spec (cryptPlan spec)

-- | Build and fill a crypt laid out by some plan.
buildPlan :: CryptSpec -> Plan -> Level
buildPlan (CryptSpec seed tier goal theme) pl = Level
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
  , lvLevers = [ Lever (mid x + 1.22 * fromIntegral ox) (cFloor c) (mid z + 1.22 * fromIntegral oz) (ox == 0) i
               | (i, b) <- zip [length hinged ..] (plBarriers pl), let (x, z, _) = baLever b, let (ox, oz) = baSide b, Just c <- [M.lookup (baLever b) cells] ]
  , lvTraps = V.fromList (map snd trapped)
  , lvWater = \q -> M.lookup (nodeAt cells q) water
  , lvHidden = (`M.lookup` hidden)
  , lvSpawns = spawns
  , lvLoot = loot
  , lvStart = (centreOf gateNode, 0)
  , lvCell = cellSize
  , lvStoreys = 1 + maximum (0 : [ k | (_, _, k) <- M.keys cells ])
  , lvStorey = \q -> let (_, _, k) = nodeAt cells q in k
  , lvMapCell = \k x z -> case (M.lookup (x, z, k) cells, M.lookup (x, z, k - 1) cells) of
      (Just c, _) | isJust (cStairs c) -> flight c k
                  | Just (_, Nothing) <- M.lookup (x, z, k) water -> col Blue 8
                  | cRoom c < 0 -> col Tan 8
                  | otherwise -> col Tan (12 + cFloor c - M.findWithDefault 0 k highest)
      (_, Just c) | isJust (cStairs c) -> flight c (k - 1)
                  | cCeil c > cFloor c + storeyRise -> col Tan 4  -- a drop into a hall
      _ -> 0
  , lvLead = lead . nodeAt cells
  , lvWay = way
  }
  where
    cells = plCells pl
    chunks = V.toList (mkChunks (4 * cellSize) (concatMap cellTris (M.toList cells) ++ gate ++ concat [ surface top [n] | (top, ns) <- plPools pl, n <- ns ]))
    props = [ Prop (STorch 0) x (y - 0.5) z 0.5 1 | (x, y, z) <- torches ] ++ litter
    Dressing usual other paving vault = dressing theme
    -- What lies about by the walls of rooms, or hangs over them. Nobody bumps
    -- into any of it.
    litter =
      [ Prop s x (if s == SRoots then cCeil c - h else cFloor c) z w h
      | (n@(cx, cz, k), c) <- M.toList cells, cRoom c >= 0, cStairs c == Nothing, S.notMember n secluded, S.notMember n busy
      , let wetHere = M.member n water
      , (s, w, h, odds) <- case theme of
          Veldrane -> []
          Ossuary -> [(SBones, 1.2, 0.6, 0.16)]
          Rootbound -> [(SRoots, 1.5, 1.5, 0.22)]
          Barrow -> [(SUrn, 0.62, 0.62, 0.14)]
          Drowned -> [(SReeds, 1.1, 1.3, 0.4)]
          Mine -> [(SCrystal, 0.8, 0.8, 0.14)]
      , wetHere == (s == SReeds) || s == SRoots, hash (seed + 28 + 1000 * k) cx cz < odds
      , (ox, oz) <- take 1 ([ o | o@(dx, dz) <- around (0, 0), solidBy c (cx + dx, cz + dz) ] ++ [ (0, 0) | wetHere ])
      , let along = 1.4 * (hash (seed + 29 + 1000 * k) cx cz - 0.5)
      , let x = mid cx + 0.9 * fromIntegral ox + along * fromIntegral (abs oz); z = mid cz + 0.9 * fromIntegral oz + along * fromIntegral (abs ox) ]
    -- Kept clear, for what is on the wall there.
    busy = S.fromList (gateNode : plBoss pl : map baLever (plBarriers pl) ++ faces ++ [ (x - dx, z - dz, k) | Vault (x, z, k) (dx, dz) _ <- plVaults pl ])
    -- Stairs are paler the higher they are.
    flight c k = col Bone (6 + 3 * (cFloor c - M.findWithDefault 0 k highest + 1.5) / flightRise)
    highest = M.fromListWith max [ (k, cFloor c) | ((_, _, k), c) <- M.toList cells, cStairs c == Nothing ]
    -- The way out, or the near end of any stairs that come before it. For
    -- someone already there, or on the stairs, it is the far end.
    lead n = case next n of
      Just q | onStairs n || onStairs q -> middle (over q)
      _ -> ahead n
      where
        ahead q = case next q of
          Just q' -> if onStairs q' then middle q else ahead q'
          Nothing -> let (x, y, z) = middle q in (x, y, if q == gateNode then fromIntegral gz * cellSize else z)
        over q = if onStairs q then maybe q over (next q) else q
        next q = listToMaybe [ q' | Just d <- [M.lookup q outward], q' <- M.findWithDefault [] q links, M.lookup q' outward == Just (d - 1) ]
        onStairs q = isJust (M.lookup q cells >>= cStairs)
    outward = reachable cells gateNode
    links = M.mapWithKey (\n _ -> nextTo cells n) cells

    -- A few cells along the shortest way, once that is longer than a few cells.
    way shut q to
      | n == m = to
      | otherwise = maybe (maybe to (along . drop 1) (search (const False))) (along . drop 1) (search blocked)
      where
        n = nodeAt cells q; m = nodeAt cells to
        blocked c = or [ shut i | Just i <- [M.lookup c doorIn], c /= n ]
        along ns = case drop 4 ns of c : _ : _ -> middle c; _ -> to
        -- Outwards from the goal, keeping the next cell towards it for each.
        search closed = go (80 :: Int) (M.singleton m m) [m]
          where
            go i seen front
              | M.member n seen = Just (trace seen n)
              | i == 0 || null front = Nothing
              | otherwise = let (seen', front') = foldl (spread closed) (seen, []) front in go (i - 1) seen' front'
        spread closed acc c = foldl (\(seen, new) c' -> if M.member c' seen || closed c' then (seen, new) else (M.insert c' c seen, c' : new)) acc (M.findWithDefault [] c links)
        trace seen c = c : [ c'' | Just c' <- [M.lookup c seen], c' /= c, c'' <- trace seen c' ]
    doorIn = M.fromList [ (nodeAt cells (dX d, dY d, dZ d), i) | (i, d) <- zip [0 ..] doors ]
    middle n@(x, z, _) = (mid x, maybe 0 (\c -> floorIn c (mid x) (mid z)) (M.lookup n cells), mid z)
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
      ((_, c) : _) -> gateOf c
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
      , hash (seed + 11 + 1000 * k) x z < odds, n /= gateNode, cStairs c == Nothing, S.notMember n secluded, n `notElem` map baLever (plBarriers pl), n `notElem` faces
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

    wallOf (cx, cz) c = if hash (seed + 12) (cRoom c + 1) 0 > 0.55 || cRoom c < 0 && hash (seed + 13) cx cz > 0.7 then other else usual

    cellTris (n@(cx, cz, _), c) = flats ++ maybe [] plate (M.lookup n plates) ++ concat [ side (stack (cx + dx) (cz + dz)) o | o@(dx, dz) <- around (0, 0) ]
      where (flats, side) = partsOf (cx, cz) c
            -- Set into the floor, whatever that is made of.
            plate t = quad t (at 15 15) (at 49 15) (at 49 49) (at 15 49)
            at u v = let x = (fromIntegral cx + u / 64) * cellSize; z = (fromIntegral cz + v / 64) * cellSize
                     in Vtx x (cFloor c + 0.006) z u v (0.95 * lightAt x (cFloor c) z)
    -- The floor and ceiling of a cell, and the wall on each side of it, given
    -- the cells beyond.
    partsOf (cx, cz) c = (ground ++ ceilQ, side)
      where
        x0 = fromIntegral cx * cellSize; z0 = fromIntegral cz * cellSize
        x1 = x0 + cellSize; z1 = z0 + cellSize
        inset x z = (x + (mid cx - x) * 0.08, z + (mid cz - z) * 0.08)
        vtx x y z u v dim = let (lx, lz) = inset x z in Vtx x y z u v (dim * lightAt lx y lz)
        flat t y dim = quad t (vtx x0 y z0 0 0 dim) (vtx x1 y z0 64 0 dim) (vtx x1 y z1 64 64 dim) (vtx x0 y z1 0 64 dim)
        ground = maybe (flat paving (cFloor c) 0.95) steps (cStairs c)
        ceilQ = flat vault (cCeil c) 0.8
        wallTex = wallOf (cx, cz) c
        -- Each step's top, and the front of the next. The front of the first
        -- belongs to the cell below, as any other rise in the floor does.
        steps (dx, dz) = concat
          [ quad paving (at 0 i y 0.95) (at 1 i y 0.95) (at 1 (i + 1) y 0.95) (at 0 (i + 1) y 0.95)
            ++ (if i + 1 < treads then quad wallTex (front 0 y) (front 1 y) (front 1 (treadTop (i + 1))) (front 0 (treadTop (i + 1))) else [])
          | i <- [0 .. treads - 1], let y = treadTop i, let front a h = let Vtx x h' z u _ l = at a (i + 1) h 0.75 in Vtx x h' z u (64 - (h - y) * 25.6) l ]
          where
            at a i h dim =
              let s = (fromIntegral i / fromIntegral treads - 0.5) * cellSize; r = (a - 0.5) * cellSize
              in vtx (mid cx + fromIntegral dx * s - fromIntegral dz * r) (cFloor c + h) (mid cz + fromIntegral dz * s + fromIntegral dx * r)
                     (64 * a) (64 * fromIntegral i / fromIntegral treads) dim
        -- Wall wherever this cell is open and nothing beyond its edge is. Along
        -- the side of stairs that is worked out for each step.
        side beyond (dx, dz) = concat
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
            pieces = if or [ sx * dx + sz * dz == 0 | q <- c : beyond, Just (sx, sz) <- [cStairs q] ] then treads else 1 :: Int
            ox = 0.01 * fromIntegral dx; oz = 0.01 * fromIntegral dz
            dim = if dx /= 0 then 0.86 else 1
            (ax, az, bx, bz) | dx > 0 = (x1, z0, x1, z1) | dx < 0 = (x0, z1, x0, z0)
                             | dz > 0 = (x1, z1, x0, z1) | otherwise = (x0, z0, x1, z0)
            point t = (ax + (bx - ax) * t, az + (bz - az) * t)
            v y = 64 - (y - cFloor c) * 25.6

    doors = hinged ++ bars ++ secrets
    bars = [ Door (mid x) (cFloor c) (mid z) (cellSize / 2) (cCeil c - cFloor c) (solidBy c (x + 1, z)) (if baFlooded b then Flood (surface (brim c) (n : links M.! n)) else Portcullis)
           | b <- plBarriers pl, let n@(x, z, _) = baNode b, Just c <- [M.lookup n cells] ]
    -- A dip is full nearly to the top.
    brim c = cFloor c + floodDepth - 0.08
    water = M.fromList ([ (n, (top, Nothing)) | (top, ns) <- plPools pl, n <- ns ]
      ++ [ (m, (brim c, Just i)) | (i, b) <- zip [length hinged ..] (plBarriers pl), baFlooded b, Just c <- [M.lookup (baNode b) cells], m <- baNode b : links M.! baNode b ])
    surface top ns = concat
      [ quad TMurk (at 0 0) (at 1 0) (at 1 1) (at 0 1)
      | (x, z, _) <- ns, let at i j = let a = fromIntegral (x + i) * cellSize; b = fromIntegral (z + j) * cellSize
                                      in Vtx a top b (fromIntegral (64 * i)) (fromIntegral (64 * j)) (lightAt (a + (mid x - a) * 0.08) (top + 0.1) (b + (mid z - b) * 0.08)) ]
    -- Flush with the wall, or as good as.
    secrets =
      [ Door (mid x - s * fromIntegral dx) (cFloor h) (mid z - s * fromIntegral dz) (cellSize / 2) (roof - cFloor h) (dx == 0)
             (Secret (dx + dz) (snd (partsOf (x - dx, z - dz) h { cCeil = roof }) [] (dx, dz)))
      | Vault n@(x, z, k) (dx, dz) _ <- plVaults pl, Just c <- [M.lookup n cells], Just h <- [M.lookup (x - dx, z - dz, k) cells]
      , let s = cellSize / 2 - 0.02, let roof = min (cCeil c) (cCeil h) ]
    secluded = S.fromList (concatMap vaCells (plVaults pl))
    -- Which secret door each of those is behind.
    hidden = M.fromList [ (n, i) | (i, v) <- zip [length hinged + length bars ..] (plVaults pl), n <- vaCells v ]
    hinged =
      [ Door (mid x) (cFloor c) (mid z) (cellSize / 2) (cCeil c - cFloor c) spansX Hinged
      | (n0@(x, z, k), c) <- M.toList cells, cRoom c < 0, cStairs c == Nothing, hash (seed + 14 + 1000 * k) x z < 0.7
      , S.notMember n0 secluded, and [ abs (bx - x) + abs (bz - z) > 1 | b <- plBarriers pl, let (bx, bz, j) = baNode b, j == k ]  -- nor hiding any bars
      , spansX <- [True, False]
      , let (jambs, ways) = if spansX then ([(x - 1, z), (x + 1, z)], [(x, z - 1), (x, z + 1)])
                                      else ([(x, z - 1), (x, z + 1)], [(x - 1, z), (x + 1, z)])
      , all (solidBy c) jambs
      , length [ () | w <- ways, Just n <- [level c w], cRoom n >= 0 ] == 1
      , not (any (solidBy c) ways) ]

    -- More of them in tougher crypts. A face looks along the corridor from the
    -- wall at one end of it, where there is a clear run of the right length.
    trapped =
      [ (n, Trap (mid x) (cFloor c) (mid z) (case views of
          (q@(qx, qz, _), (dx, dz)) : _ | hash (seed + 27 + 1000 * k) x z < 0.6, Just e <- M.lookup q cells ->
            Spitter (mid qx + 1.2 * fromIntegral dx) (cFloor e + 1.45) (mid qz + 1.2 * fromIntegral dz) (dx == 0)
          _ -> Spikes))
      | (n@(x, z, k), c) <- take (2 + tier `div` 2) [ (q, c) | q <- plTraps pl, all ((> 1) . paces q) shutters, Just c <- [M.lookup q cells] ]
      , let views = [ (last run, d) | d <- around (0, 0), let run = clearRun c n d, length run >= 2, length run <= 7, plain (last run) ] ]
    clearRun c (x, z, k) d@(dx, dz) = case M.lookup q cells of
      Just e | abs (cFloor e - cFloor c) <= 0.5, cStairs e == Nothing, q `notElem` shutters, S.notMember q secluded -> q : clearRun c q d
             | otherwise -> [q, gateNode]  -- something else is there
      Nothing -> [ gateNode | not (solidBy c (x + dx, z + dz)) ]
      where q = (x + dx, z + dz, k)
    plain q = q /= gateNode && q `notElem` map baLever (plBarriers pl)
    shutters = map baNode (plBarriers pl) ++ [ nodeAt cells (dX d, dY d, dZ d) | d <- hinged ]
    paces (x, z, k) (x', z', k') = if k == k' then abs (x - x') + abs (z - z') else 1000 :: Int
    faces = [ nodeAt cells (x, y - 1, z) | (_, Trap _ _ _ (Spitter x y z _)) <- trapped ]
    plates = M.fromList [ (n, case tpMake t of Spikes -> TSpikePlate; Spitter {} -> TPlate) | (n, t) <- trapped ]

    otherRooms = [ r | r@(i, _) <- plRooms pl, i /= 0 ]
    spots (i, Chamber x z k0 w d) k n =
      take n [ centreOf (cx, cz, k0) | j <- [0 .. 40]
             , let cx = x + hashI w (seed + k) i j, let cz = z + hashI d (seed + k + 1) i j
             , Just c <- [M.lookup (cx, cz, k0) cells], cRoom c == i, (cx, cz, k0) /= plBoss pl ]
    -- The goal's creature is always first in the list.
    -- Some of the residents give way to others that suit the place, and those of
    -- a nest of rats come in twos.
    suited h l = case (theme, l) of
      (Ossuary, LGhoul) | h < 0.55 -> LSkeleton
      (Rootbound, LSkeleton) | h < 0.6 -> LRat
      (Barrow, LRat) | h < 0.5 -> LSkeleton
      (Drowned, LSkeleton) | h < 0.5 -> LGhoul
      _ -> l
    litters = [ (LRat, q) | theme == Rootbound, r@(i, _) <- otherRooms, hash (seed + 31) i 0 < 0.5, q <- take 1 (vacant residents r 70) ]
    keeper = case goal of Story -> LLich; Slay l -> l; Fetch -> LGhoul; Rescue l -> l; Deliver _ -> LGhoul
    spawns = (keeper, centreOf (plBoss pl)) : residents ++ extras
    residents = concat
      [ zipWith (\j q -> (haunt i j (suited (hash (seed + 30) i j) (kind (hash (seed + 15) i j))), q)) [0 ..] (spots r 20 (1 + hashI (3 + tier `div` 4) (seed + 16) i 0))
      | r@(i, _) <- otherRooms ]
    kind h | h < 0.4 - harder = LRat | h < 0.75 - harder = LSkeleton | h < 1.28 - harder = LGhoul | otherwise = LLich
    -- From the second tier, wraiths take the place of some of the others, and
    -- from the third, ironbound do too.
    haunt i j l | tier >= 2 && hash (seed + 21) i j < 0.08 + 0.012 * fromIntegral tier + (if theme == Drowned then 0.08 else 0) = LWraith
                | tier >= 3 && hash (seed + 24) i j < 0.05 + 0.01 * fromIntegral tier + (if theme `elem` [Barrow, Mine] then 0.07 else 0) = LIronbound
                | otherwise = l
    -- Mimics wait in some rooms; from the fourth tier, one room (later two)
    -- holds a gravecaller with servants to raise.
    extras = mimics ++ callers ++ litters
    callers = [ s | (n, r) <- zip [0 ..] callerRooms, s <- zip [LCaller, LSkeleton, if n == (0 :: Int) then LGhoul else LSkeleton] (vacant (residents ++ litters) r 50) ]
    mimics = [ (LMimic, q) | r@(i, _) <- otherRooms, hash (seed + 23) i 0 < (if theme == Mine then 0.35 else 0.15), q <- take 1 (vacant (residents ++ litters ++ callers) r 60) ]
    callerRooms = take (if tier >= 8 then 2 else if tier >= 4 then 1 else 0) (sortOn (\(i, _) -> hash (seed + 22) i 0) otherRooms)
    vacant taken r k = nub [ s | s <- spots r k 41, s `notElem` map snd taken ]
    harder = 0.035 * fromIntegral tier
    loot = [ (LootRelic, beside (0.9, 0.9) (centreOf (plBoss pl))) | goal `elem` [Story, Fetch] ] ++ concat
      [ [ (if hash (seed + 17) i j < 0.3 then LootPotion else LootGold ((5 + hashI 40 (seed + 18) i j) * (4 + tier) `div` 4), beside (0.6, -0.6) q)
        | (j, q) <- zip [0 ..] (spots r 30 (hashI 3 (seed + 19) i 0)) ]
      | r@(i, _) <- otherRooms ] ++ concat
      -- Every vault is worth finding.
      [ zip (LootPotion : [ LootGold ((25 + hashI 50 (seed + 25) i j) * (4 + tier) `div` 4) | j <- [0, 1] ])
            (map centreOf (sortOn (\(x, z, _) -> hash (seed + 26) x z) (drop 1 (vaCells v))))
      | (i, v) <- zip [0 ..] (plVaults pl) ]
