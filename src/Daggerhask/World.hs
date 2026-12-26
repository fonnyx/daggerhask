-- | Static level data shared by the overworld and the dungeon.
module Daggerhask.World
  ( Area (..), Place, timeOfDay, storeysApart, climb, headroom, Level (..), groundOf, Prop (..), Obstacle (..), Portal (..), Service (..), Door (..), DoorMake (..), floodDepth, Lever (..), Trap (..), TrapMake (..), Loot (..)
  , Vtx (..), Tri (..), Chunk (..), quad, mkChunk, mkChunks
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8)

import Daggerhask.Noise (ffloor)
import Daggerhask.Sprites (Look, Sprite)
import Daggerhask.Texture (Tex)

-- | All the building interiors are one area, each where its building stands.
data Area = Wilds | Crypt | Indoors deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | A point: x, height and z. Where somebody is means where their feet are.
type Place = (Float, Float, Float)

-- | The day that a time by the clock falls on, from 0, and the minutes since its
-- midnight. The clock itself is a Double, as a Float stops within weeks: the
-- length of a frame becomes too little to add to it.
timeOfDay :: Double -> (Int, Float)
timeOfDay t = (day, realToFrac (t - 1440 * fromIntegral day)) where day = floor (t / 1440)

-- | Too far apart in height to be on the same storey.
storeysApart :: Float -> Float -> Bool
storeysApart y y' = abs (y - y') > 2.5

-- | The highest step a body can take, and the least room it needs above its
-- feet, in metres.
climb, headroom :: Float
climb = 0.65
headroom = 1.5

-- | What happens when a portal is used. Crypts are numbered by site.
data Service = Tavern | Store | Temple | Enchanter | House | LeaveHouse | EnterCrypt !Int | LeaveCrypt
  | JobOffer | JobTerms  -- ^ conversations with the innkeeper
  | Signpost !Int        -- ^ at a road out of a settlement
  | WeaponRack           -- ^ the weapons page of the store's menu
  | EnchantMenu | RingCase  -- ^ pages of the enchanter's menu
  | MarkMenu             -- ^ what to do with a mark that Recall has set
  deriving (Eq, Show, Read)

-- | A static billboard standing at a position, with its world size.
data Prop = Prop { pSprite :: !Sprite, pX, pY, pZ, pW, pH :: !Float }

-- | An upright cylinder that bodies slide around: the solid part of a prop.
data Obstacle = Obstacle { obX, obZ, obRadius, obTop :: !Float }

data Portal = Portal { ptX :: !Float, ptY :: Float, ptZ :: !Float, ptService :: !Service, ptName :: String }

-- | Something filling a passage until it is opened. 'dSpansX' ones run along x.
data Door = Door { dX, dY, dZ, dHalf, dHeight :: !Float, dSpansX :: !Bool, dMake :: !DoorMake }

-- | How far the water of a 'Flood' goes down.
floodDepth :: Float
floodDepth = 1

data DoorMake
  = Hinged
  | Portcullis  -- ^ can be seen and shot through, and opens only to its lever
  | Flood [Tri]  -- ^ water too deep to wade, as wide as it is long, which drains away for a lever; its surface when full
  | Secret !Int [Tri]  -- ^ made of the wall it is part of, and opens towards higher coordinates (1) or lower ones (-1)

-- | On a wall, over a place on the floor. It opens one door, for good.
data Lever = Lever { leX, leY, leZ :: !Float, leSpansX :: !Bool, leDoor :: !Int }

-- | A plate in the floor that sets something off when it is trodden on: where
-- its middle is.
data Trap = Trap { tpX, tpY, tpZ :: !Float, tpMake :: !TrapMake }

data TrapMake
  = Spikes                               -- ^ out of holes in the plate
  | Spitter !Float !Float !Float !Bool   -- ^ fire from a stone face: where its mouth is, and whether its wall runs along x
  deriving (Eq, Show)

data Loot = LootGold !Int | LootPotion | LootRelic deriving (Eq, Show, Read)

-- | A level is asked about a point by x, its height and z. Only a crypt has
-- storeys, so the others ignore the height.
data Level = Level
  { lvArea :: !Area
  , lvChunksNear :: Float -> Float -> Float -> [Chunk]  -- ^ those within a distance of a point, and perhaps others
  , lvFloor, lvCeil :: Float -> Float -> Float -> Float
    -- ^ around someone whose feet come there at that height: the highest floor they could step up to, and what is above it
  , lvFloors :: Float -> Float -> [Float]        -- ^ of every storey at x and z, lowest first
  , lvSolid :: Float -> Float -> Float -> Bool   -- ^ inside a wall, a building or the rock around a crypt
  , lvDeep :: Float -> Float -> Bool    -- ^ in water too deep to wade
  , lvPropsNear :: Float -> Float -> Float -> [Prop]  -- ^ as 'lvChunksNear'
  , lvObstacles :: Float -> Float -> [Obstacle]  -- ^ those within a metre of a point, and perhaps others
  , lvPortals :: [Portal]               -- ^ every one, nearest the start first
  , lvPortalsNear :: Float -> Float -> [Portal]  -- ^ those within a few metres of a point, and perhaps others
  , lvDoors :: V.Vector Door
  , lvLevers :: [Lever]
  , lvTraps :: V.Vector Trap
  , lvWater :: Place -> Maybe (Float, Maybe Int)
    -- ^ how high the water stands where someone is, and the 'Flood' it drains away with
  , lvHidden :: (Int, Int, Int) -> Maybe Int   -- ^ the secret door that a cell is behind: x, z and storey
  , lvSpawns :: [(Look, Place)]         -- ^ creatures there at the start of the game
  , lvLoot :: [(Loot, Place)]
  , lvStart :: (Place, Float)           -- ^ with yaw
  , lvCell :: !Float                    -- ^ automap cell size
  , lvStoreys :: !Int
  , lvStorey :: Place -> Int            -- ^ numbered upwards from 0
  , lvMapCell :: Int -> Int -> Int -> Word8  -- ^ automap colour on some storey, 0 for nothing
  , lvLead :: Place -> Place            -- ^ where to head for next to leave a crypt: the way out, or some stairs
  , lvWay :: (Int -> Bool) -> Place -> Place -> Place
    -- ^ where to head for next to get from one place to another, if that is far
    -- to walk in a crypt. The way avoids doors that are shut, if it can
  }

-- | The ground at x and z, where a level has only one storey.
groundOf :: Level -> Float -> Float -> Float
groundOf lv x z = case lvFloors lv x z of y : _ -> y; [] -> 0

-- | World position, texel coordinates, baked light.
data Vtx = Vtx !Float !Float !Float !Float !Float !Float

data Tri = Tri !Tex !Vtx !Vtx !Vtx

-- | Two triangles from four corners in order around the edge.
quad :: Tex -> Vtx -> Vtx -> Vtx -> Vtx -> [Tri]
quad t a b c d = [Tri t a b c, Tri t a c d]

-- | A spatial bucket of triangles: 18 floats and one texture id each.
data Chunk = Chunk
  { chX, chZ, chRadius :: !Float
  , chTex :: !(U.Vector Int)
  , chData :: !(U.Vector Float)
  }

mkChunks :: Float -> [Tri] -> V.Vector Chunk
mkChunks size tris = V.fromList (map mkChunk (M.elems buckets))
  where
    buckets = M.fromListWith (++) [ (key t, [t]) | t <- tris ]
    key (Tri _ (Vtx x _ z _ _ _) (Vtx x' _ z' _ _ _) (Vtx x'' _ z'' _ _ _)) =
      (ffloor ((x + x' + x'') / 3 / size), ffloor ((z + z' + z'') / 3 / size))

-- | One chunk from some triangles, of which there must be at least one.
mkChunk :: [Tri] -> Chunk
mkChunk ts = Chunk cx cz r (U.fromList [ fromEnum t | Tri t _ _ _ <- ts ]) (U.fromList (concat [ [x, y, z, u, v, l] | Vtx x y z u v l <- vs ]))
  where
    vs = concat [ [a, b, c] | Tri _ a b c <- ts ]
    xs = [ x | Vtx x _ _ _ _ _ <- vs ]; zs = [ z | Vtx _ _ z _ _ _ <- vs ]
    cx = (minimum xs + maximum xs) / 2; cz = (minimum zs + maximum zs) / 2
    r = maximum [ sqrt ((x - cx) * (x - cx) + (z - cz) * (z - cz)) | (x, z) <- zip xs zs ]
