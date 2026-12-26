-- | The synthesiser's building blocks, from which "Daggerhask.Sound" makes
-- noises and "Daggerhask.Instruments" makes notes.
module Daggerhask.Synth
  ( Wave, sampleRate, tone, samples, white, shape, lowpass, highpass, resonate, mix, gain, after, finish, decay, swell, throat, bell, knock, loopable
  ) where

import qualified Data.Vector.Unboxed as U

import Daggerhask.Noise (ffloor, hash)

-- | Mono samples in -1..1.
type Wave = U.Vector Float

sampleRate :: Int
sampleRate = 22050

-- | Samples of a function of time in seconds.
tone :: Float -> (Float -> Float) -> Wave
tone dur f = U.generate (samples dur) (\i -> f (fromIntegral i / fromIntegral sampleRate))

samples :: Float -> Int
samples dur = round (dur * fromIntegral sampleRate)

white :: Int -> Float -> Wave
white seed dur = U.generate (samples dur) (\i -> hash (500 + seed) i 0 * 2 - 1)

shape :: (Float -> Float) -> Wave -> Wave
shape env = U.imap (\i x -> x * env (fromIntegral i / fromIntegral sampleRate))

lowpass, highpass :: Float -> Wave -> Wave
lowpass f = U.postscanl' (\y x -> y + k * (x - y)) 0
  where k = 1 - exp (-2 * pi * f / fromIntegral sampleRate)
highpass f w = U.zipWith (-) w (lowpass f w)

-- | Ring at a frequency with a given bandwidth, at roughly unit gain.
resonate :: Float -> Float -> Wave -> Wave
resonate f bw w = U.map fst (U.postscanl' go (0, 0) w)
  where
    r = exp (-pi * bw / fromIntegral sampleRate)
    c = 2 * r * cos (2 * pi * f / fromIntegral sampleRate)
    go (y1, y2) x = let y = (1 - r) * x + c * y1 - r * r * y2 in (y, y1)

mix :: [Wave] -> Wave
mix ws = U.generate (maximum (0 : map U.length ws)) (\i -> sum [ w U.! i | w <- ws, i < U.length w ])

gain :: Float -> Wave -> Wave
gain k = U.map (* k)

after :: Float -> Wave -> Wave
after t w = U.replicate (samples t) 0 U.++ w

-- | Scale to a peak and fade the ends so that nothing clicks.
finish :: Float -> Wave -> Wave
finish peak w = U.imap (\i x -> x * k * min 1 (fromIntegral (min i (n - 1 - i)) / 60)) centred
  where
    n = U.length w
    centred = highpass 25 w
    k = peak / max 1e-6 (U.maximum (U.map abs centred))

decay :: Float -> Float -> Float
decay t60 t = exp (-6.9 * t / t60)

-- | Rise over @a@ seconds, then fall to nothing at @d@.
swell :: Float -> Float -> Float -> Float
swell a d t | t < a = t / a
            | otherwise = max 0 (1 - (t - a) / (d - a)) ** 1.5

-- | A throat: a rough buzz at a moving pitch, coloured by formants.
throat :: Int -> Float -> (Float -> Float) -> Float -> [(Float, Float, Float)] -> Wave
throat seed dur pitch rough formants = mix [ gain g (resonate f bw source) | (f, bw, g) <- formants ]
  where
    phase = U.postscanl' (+) 0 (tone dur (\t -> pitch t * (1 + rough * (hash seed (ffloor (t * 90)) 1 - 0.5)) / fromIntegral sampleRate))
    source = U.imap (\i p -> let x = p - fromIntegral (ffloor p) in 2 * x - 1 + rough * 0.6 * (hash seed i 2 - 0.5)) phase

bell :: Float -> Float -> Wave
bell f dur = tone dur (\t -> sum [ a * decay (dur * d) t * sin (2 * pi * f * m * t) | (m, a, d) <- [(1, 1, 1), (2.01, 0.4, 0.7), (3.02, 0.22, 0.5), (5.4, 0.1, 0.25)] ])

knock :: Float -> Float -> Wave
knock f t60 = tone (t60 * 1.2) (\t -> decay t60 t * sin (2 * pi * f * (t + 0.012 * exp (-t * 60))))

-- | Make a loop seamless by blending its tail into its head.
loopable :: Float -> Wave -> Wave
loopable overlap w = U.generate n (\i -> if i < m then let k = fromIntegral i / fromIntegral m in w U.! i * sqrt k + w U.! (n + i) * sqrt (1 - k) else w U.! i)
  where m = samples overlap; n = U.length w - m
