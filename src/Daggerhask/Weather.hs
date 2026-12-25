-- | Showers that pass over the province now and then, as snow on high ground. Like the birds, they
-- follow from the clock alone, so they need no saving, and carry on overhead
-- while the player is down a crypt, asleep or on the road.
module Daggerhask.Weather (Weather (..), weatherAt, snowAt) where

import Daggerhask.Noise
import Daggerhask.Province (groundAt, snowLine)

-- | How far clouds have covered the sky, and how hard rain or snow is falling, from 0 to 1.
data Weather = Weather { wtCloud, wtFall :: !Float } deriving (Eq, Show)

-- | The day is divided into watches, in minutes, some of which have a shower.
watch :: Double
watch = 180

-- | How long clouds take to gather before the rain starts, and to clear after
-- it ends; and how long the rain takes to set in, and to ease off.
gathering, easing :: Float
gathering = 12
easing = 8

-- | How much of what falls at x and z is snow, from 0 to 1. There is sleet just
-- below where snow lies.
snowAt :: Float -> Float -> Float
snowAt x z = smooth (max 0 (min 1 ((groundAt x z - snowLine) / 12 + 1)))

-- | The weather at a time by the game's clock.
weatherAt :: Double -> Weather
weatherAt clock
  | pick 0 > 0.35 = Weather 0 0
  | otherwise = Weather (ramp gathering (begins - gathering) (ends + gathering)) (heavy * ramp easing begins ends)
  where
    nth = floor (clock / watch) :: Int
    into = realToFrac (clock - watch * fromIntegral nth)
    -- With these seeds a new game starts dry, and has its first shower after noon.
    pick k = hash (1760 + k) nth 0
    -- The whole of it, clouds and all, fits in its watch.
    lasts = 40 + 60 * pick 1
    begins = gathering + (realToFrac watch - lasts - 2 * gathering) * pick 2
    ends = begins + lasts
    heavy = 0.5 + 0.5 * pick 3
    ramp over from to = smooth (max 0 (min 1 (min (into - from) (to - into) / over)))
