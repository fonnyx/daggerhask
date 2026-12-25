-- | Birds over the wilds by day. Nothing about them is kept: where each one is
-- follows from the clock alone, so they need no saving and are the same for
-- anyone who comes by at the same time.
module Daggerhask.Birds (Fowl (..), Bird (..), birdsNear, birdRange, wingspan) where

import qualified Data.Set as S

import Daggerhask.Game.State (wrap)
import Daggerhask.Noise
import Daggerhask.Province
import Daggerhask.World (timeOfDay)

data Fowl = Rook | Gull | Buzzard deriving (Eq, Show, Enum, Bounded)

data Bird = Bird
  { bdFowl :: !Fowl
  , bdX, bdY, bdZ :: !Float
  , bdYaw :: !Float
  , bdBank :: !Float            -- ^ how far it leans into its turn, to the right if positive
  , bdInner, bdOuter :: !Float  -- ^ how far each half of a wing is raised, in radians
  } deriving (Eq, Show)

-- | How far off a bird can be seen, by when it has faded into the haze.
birdRange :: Float
birdRange = 300

-- | From tip to tip, in metres. A little generous, or they would be mere dots.
wingspan :: Fowl -> Float
wingspan f = case f of Rook -> 1.2; Gull -> 1.4; Buzzard -> 2

-- | The country is divided into squares, some of which are home to a flock.
square :: Float
square = 200

-- | Those with a settlement in them always are.
settled :: S.Set (Int, Int)
settled = S.fromList [ (ffloor (tnX t / square), ffloor (tnZ t / square)) | t <- towns ]

-- | Every bird that might be seen from somewhere, by the game's clock.
birdsNear :: Double -> Float -> Float -> [Bird]
birdsNear clock x z =
  [ b | i <- across x, j <- across z, hash 700 i j < 0.4 || S.member (i, j) settled, b <- flock clock i j
      , (bdX b - x) ^ (2 :: Int) + (bdZ b - z) ^ (2 :: Int) < birdRange * birdRange ]
  where across a = [ffloor ((a - birdRange - 80) / square) .. ffloor ((a + birdRange + 80) / square)]

-- | The birds of one square, which wheel about above it from dawn until dusk.
flock :: Double -> Int -> Int -> [Bird]
flock clock i j
  | up <= 0 = []
  | otherwise = map bird [0 .. count - 1]
  where
    pick k = hash (701 + k) i j
    homeX = (fromIntegral i + 0.3 + 0.4 * pick 0) * square
    homeZ = (fromIntegral j + 0.3 + 0.4 * pick 1) * square
    fowl = case landAt homeX homeZ of Fen -> Gull; Highland -> Buzzard; Heath | pick 2 < 0.5 -> Buzzard; _ -> Rook
    -- How many, how far apart, how wide and high they circle, and how fast.
    (count, apart, radius, height, speed) = case fowl of
      Rook -> (5 + floor (6 * pick 3), 16, 34 + 18 * pick 4, 24 + 12 * pick 5, 9)
      Gull -> (3 + floor (5 * pick 3), 26, 30 + 16 * pick 4, 22 + 12 * pick 5, 8)
      Buzzard -> (1 + floor (1.4 * pick 3), 34, 26 + 12 * pick 4, 40 + 18 * pick 5, 7.5) :: (Int, Float, Float, Float, Float)
    way = if pick 6 < 0.5 then 1 else -1
    -- High enough to clear any hill on the way round.
    top = height + maximum (groundAt homeX homeZ : [ groundAt (homeX + r * sin a) (homeZ + r * cos a) | k <- [0 .. 7 :: Int], let a = fromIntegral k * pi / 4, r <- [radius, 1.25 * radius + apart / 2] ])

    -- They rise from their roosts in the morning, and sink back at dusk.
    up = smooth (max 0 (min 1 (min (hour - 5.6 - 0.5 * pick 7) (19.8 - 0.4 * pick 8 - hour) * 6)))
    hour = snd (timeOfDay clock) / 60
    now = clock * 5  -- in seconds

    -- An angle that goes round so many times a second. Worked out in full
    -- precision, as the clock may have been running for years.
    turning :: Double -> Float -> Float -> Float
    turning t rate from = 2 * pi * realToFrac (c - fromIntegral (floor c :: Int))
      where c = t * realToFrac rate + realToFrac from

    bird k = Bird fowl x (low + (high - low) * up) z yaw bank (rest + beat) (rest + bend + beat')
      where
        own n = hash (720 + n) (i * 4096 + j) k
        (x, z) = along now
        high = top + 4 * (own 2 - 0.5) + 1.2 * sin (turning now 0.06 (own 3)) + 3 * sin (turning now 0.013 (pick 9))
        low = if up < 1 then groundAt x z - 1 else high
        along t = ( homeX + radius * (cos a + 0.25 * cos (2 * a + 6 * pick 10)) + apart * (own 0 - 0.5) + 2.5 * sin (turning t 0.07 (own 4))
                  , homeZ + radius * (sin a + 0.25 * sin (2 * a + 6 * pick 10)) + apart * (own 1 - 0.5) + 2.5 * sin (turning t 0.055 (own 5)) )
          where a = turning t (way * speed / (2 * pi * radius)) (pick 11)
        heading t = let (x0, z0) = along t; (x1, z1) = along (t + 0.1) in atan2 (x1 - x0) (z1 - z0)
        yaw = heading now
        bank = max (-0.7) (min 0.7 (atan (speed * wrap (heading (now + 0.2) - yaw) / 0.2 / 9.8)))

        -- Rooks row along with short glides, and buzzards hardly ever stir.
        (beats, effort, rest, bend) = case fowl of
          Rook -> (2.9, 0.75 + 1.2 * lull, 0.12, -0.06)
          Gull -> (2.2, 0.3 + 1.4 * lull, 0.24, -0.38)
          Buzzard -> (1.8, 4 * lull - 3.2, 0.2, 0.06)
        lull = sin (turning now (0.09 + 0.05 * own 6) (own 7))
        effort' = max 0 (min 1 effort)
        stroke = turning now (beats * (0.92 + 0.16 * own 8)) (own 9)
        beat = 0.62 * effort' * sin stroke
        beat' = beat + 0.5 * effort' * sin (stroke - 1.2)  -- the tips lag behind
