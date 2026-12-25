-- | Synthesised sound effects and ambience, and a small software mixer.
module Daggerhask.Sound
  ( Sound (..), Wave, wave, isBed, sampleRate
  , Cue (..), Mixer, newMixer, addCues, mixBlock, voicesPlaying
  ) where

import Data.Int (Int16)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import Daggerhask.Noise (ffloor, hash)

data Sound
  = StepStone | StepDirt | StepWood | StepWater | Swing | Clang | Parry | HitFlesh | HitBone | HitIron | Grunt | Groan
  | RatSqueak | BoneRattle | GhoulMoan | LichWhisper
  | WolfGrowl | WolfHowl | WraithSigh | MimicSnarl | CallerChant | IronGroan
  | DoorCreak | DoorThud | BarsRise | StoneGrind | LeverClunk | TrapClick | SpikesRise | Landing | WaterDrains | Gate
  | CastFire | FireBurst | CastFrost | FrostBurst | CastBlink | CastSight | CastRecall | SpellDrunk
  | Coins | Glass | Drink | Equip | Page | LevelUp | Fanfare
  | BedDay | BedNight | BedCrypt | BedHearth | BedRain   -- ^ looping ambience
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Mono samples in -1..1.
type Wave = U.Vector Float

sampleRate :: Int
sampleRate = 22050

isBed :: Sound -> Bool
isBed s = s >= BedDay

wave :: Sound -> Wave
wave s = waves V.! fromEnum s

waves :: V.Vector Wave
waves = V.fromList (map synth [minBound .. maxBound])

-- Building blocks --------------------------------------------------------------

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

-- The sounds -------------------------------------------------------------------

-- | Phase of a wolf's howl, which climbs, holds and falls away.
howl :: Float -> Float
howl t = 2 * pi * (330 * t + 190 * min 0.6 t * (if t < 0.6 then t / 1.2 else 0.5) + 190 * max 0 (t - 0.6) - 40 * max 0 (t - 1.6) ^ (2 :: Int)) + 1.5 * sin (2 * pi * 5 * t)

synth :: Sound -> Wave
synth s = case s of
  StepStone -> finish 0.8 (mix [shape (decay 0.07) (lowpass 700 (lowpass 1400 (white 1 0.14))), gain 0.4 (knock 170 0.08), after 0.045 (gain 0.08 (shape (decay 0.05) (highpass 900 (white 2 0.08))))])
  StepDirt -> finish 0.7 (mix [shape (swell 0.02 0.16) (highpass 300 (lowpass 1000 (lowpass 1800 (white 3 0.17)))), gain 0.2 (knock 130 0.1)])
  StepWood -> finish 0.75 (mix [gain 0.9 (knock 105 0.12), gain 0.35 (knock 240 0.07), gain 0.9 (shape (decay 0.05) (lowpass 900 (white 4 0.1)))])
  StepWater -> finish 0.7 (mix [shape (swell 0.02 0.2) (sweep 62 0.22 500 1300), after 0.05 (gain 0.5 (tone 0.09 (\t -> swell 0.02 0.08 t * sin (2 * pi * (420 * t + 1500 * t * t))))), after 0.11 (gain 0.35 (tone 0.07 (\t -> swell 0.02 0.06 t * sin (2 * pi * (640 * t + 2200 * t * t)))))])
  Swing -> finish 0.7 (shape (swell 0.12 0.3) (sweep 4 0.3 500 1700))
  Clang -> finish 0.85 (mix [gain 0.7 (knock 190 0.12), gain 0.35 (bell 640 0.22), gain 1.2 (shape (decay 0.05) (lowpass 2400 (white 8 0.1)))])
  Parry -> finish 0.85 (mix [gain 0.5 (bell 1480 0.9), gain 0.35 (bell 2230 0.7), gain 0.2 (bell 3710 0.4), gain 0.8 (shape (decay 0.03) (highpass 1500 (white 9 0.08)))])
  HitFlesh -> finish 0.95 (mix [gain 0.7 (knock 135 0.18), gain 1.8 (shape (decay 0.12) (lowpass 1100 (white 5 0.2))), after 0.03 (shape (decay 0.09) (resonate 480 300 (white 6 0.15)))])
  HitBone -> finish 0.9 (mix ([after d (gain g (resonate f 60 (shape (decay 0.012) (white (7 + i) 0.2)))) | (i, (d, f, g)) <- zip [0 ..] [(0, 1150, 1), (0.018, 1900, 0.7), (0.06, 840, 0.6), (0.11, 1500, 0.35)]] ++ [gain 0.12 (knock 110 0.12)]))
  HitIron -> finish 0.85 (mix [gain 0.6 (knock 150 0.16), gain 0.4 (bell 430 0.6), gain 0.3 (bell 1130 0.4), gain 0.9 (shape (decay 0.05) (lowpass 2600 (white 50 0.1)))])
  Grunt -> finish 0.85 (shape (swell 0.03 0.28) (throat 11 0.28 (\t -> 150 - 170 * t) 0.25 [(620, 110, 1), (1050, 140, 0.6), (2400, 250, 0.2)]))
  Groan -> finish 0.9 (shape (swell 0.08 1.3) (throat 12 1.3 (\t -> 135 - 60 * t) 0.35 [(560, 110, 1), (900, 140, 0.6), (2300, 250, 0.15)]))
  RatSqueak -> finish 0.6 (mix [ after d (tone 0.11 (\t -> swell 0.015 0.1 t * sin (2 * pi * (f * t + 2600 * t * t) + 1.6 * sin (2 * pi * 75 * t)))) | (d, f) <- [(0, 1900), (0.13, 2250), (0.23, 2050)] ])
  BoneRattle -> finish 0.6 (mix [ after (0.055 * i + 0.03 * hash 21 k 0) (gain (0.4 + 0.6 * hash 22 k 0) (resonate (800 + 1300 * hash 23 k 0) 90 (shape (decay 0.01) (white (30 + k) 0.09)))) | k <- [0 .. 9], let i = fromIntegral k ])
  GhoulMoan -> finish 0.8 (shape (swell 0.35 1.5) (throat 13 1.5 (\t -> 82 + 14 * sin (t * 4) - 12 * t) 0.7 [(380, 90, 1), (820, 120, 0.7), (1900, 200, 0.15)]))
  LichWhisper -> finish 0.7 (mix [ shape (\t -> swell 0.4 1.8 t * (0.55 + 0.45 * sin (t * 21 + 3 * sin (t * 5)))) (mix [resonate 900 160 breath, gain 0.8 (resonate 1700 200 breath), gain 0.5 (resonate 3100 300 breath)])
                                 , gain 0.05 (shape (swell 0.5 1.8) (throat 14 1.8 (const 55) 0.2 [(240, 90, 1)])) ])
  WolfGrowl -> finish 0.75 (shape (swell 0.08 0.7) (throat 41 0.7 (\t -> 74 + 20 * t) 1.1 [(420, 120, 1), (950, 180, 0.7), (2100, 300, 0.25)]))
  WolfHowl -> finish 0.7 (shape (swell 0.5 2.6) (tone 2.6 (\t -> let a = howl t in sin a + 0.35 * sin (2 * a) + 0.12 * sin (3 * a))))
  WraithSigh -> finish 0.65 (shape (swell 0.35 1.3) (mix [resonate 620 60 (white 42 1.3), gain 0.7 (resonate 1240 90 (white 43 1.3)), gain 0.3 (resonate 2500 200 (white 44 1.3))]))
  MimicSnarl -> finish 0.85 (mix [shape (swell 0.02 0.45) (throat 45 0.45 (\t -> 190 - 150 * t) 1.2 [(700, 160, 1), (1500, 220, 0.7)]), gain 0.25 (bell 2300 0.35), after 0.07 (gain 0.2 (bell 2900 0.3))])
  CallerChant -> finish 0.75 (shape (swell 0.2 1.2) (throat 46 1.2 (\t -> if t < 0.45 then 98 else if t < 0.8 then 116 else 87) 0.2 [(330, 70, 1), (870, 100, 0.6), (2300, 200, 0.15)]))
  -- Plates grinding, then settling with a hollow clank.
  IronGroan -> finish 0.75 (mix [gain 0.8 creak, gain 0.12 (shape (swell 0.2 0.8) (throat 51 0.8 (const 46) 0.9 [(210, 60, 1), (640, 90, 0.6)])), after 0.5 (gain 0.35 (bell 310 0.6)), after 0.58 (gain 0.2 (bell 505 0.4))])
  DoorCreak -> finish 0.7 (mix [gain 0.9 creak, gain 0.25 (knock 120 0.08)])
  DoorThud -> finish 0.9 (mix [gain 0.7 (knock 115 0.3), gain 1.6 (shape (decay 0.1) (lowpass 900 (white 15 0.15))), after 0.05 (gain 0.12 (resonate 1400 70 (shape (decay 0.02) (white 16 0.2))))])
  -- A chain taken up link by link as the bars scrape, then the catch.
  BarsRise -> finish 0.85 (echo 0.17 0.35 4 (mix ([gain 0.5 (shape (swell 0.1 0.6) (resonate 900 260 (white 53 0.65))), after 0.6 (gain 0.6 (knock 105 0.3)), after 0.6 (gain 0.3 (bell 390 0.5))]
    ++ [ after (0.075 * i) (gain 0.22 (bell (760 + 160 * hash 54 k 0) 0.12)) | k <- [0 .. 7], let i = fromIntegral k ])))
  -- Stone dragged over stone.
  StoneGrind -> finish 0.85 (mix [gain 2 (shape (\t -> swell 0.12 0.8 t * (0.6 + 0.4 * hash 55 (ffloor (t * 45)) 0)) (lowpass 420 (white 56 0.8))), gain 0.4 (shape (swell 0.1 0.7) (resonate 640 200 (white 57 0.75))), after 0.7 (gain 0.5 (knock 80 0.25))])
  LeverClunk -> finish 0.8 (mix [gain 0.3 (bell 720 0.15), after 0.12 (gain 0.7 (knock 160 0.12)), after 0.12 (gain 0.3 (bell 470 0.25))])
  TrapClick -> finish 0.7 (mix [gain 0.5 (knock 210 0.06), gain 0.5 (resonate 1700 120 (shape (decay 0.015) (white 58 0.08))), after 0.07 (gain 0.4 (knock 130 0.12))])
  SpikesRise -> finish 0.85 (mix [gain 0.7 (shape (swell 0.02 0.22) (highpass 1800 (sweep 59 0.24 1800 4200))), after 0.05 (gain 0.35 (bell 1650 0.5)), after 0.06 (gain 0.25 (bell 2380 0.4)), after 0.05 (gain 0.5 (knock 150 0.12))])
  Landing -> finish 0.95 (mix [gain 0.8 (knock 85 0.25), gain 1.6 (shape (decay 0.12) (lowpass 700 (white 60 0.2))), after 0.04 (gain 0.3 (shape (decay 0.06) (lowpass 1500 (white 61 0.1))))])
  -- A rush that sinks and thins, and a gurgle at the end.
  WaterDrains -> finish 0.8 (echo 0.19 0.35 4 (mix ([gain 1.2 (shape (swell 0.3 2) (lowpass 900 (white 63 2))), gain 0.6 (shape (swell 0.4 2) (sweep 64 2 900 300)), gain 0.3 (knock 90 0.4)]
    ++ [ after (1.2 + 0.11 * i) (gain 0.3 (tone 0.1 (\t -> swell 0.03 0.09 t * sin (2 * pi * ((230 + 170 * hash 65 k 0) * t + 900 * t * t))))) | k <- [0 .. 7], let i = fromIntegral k ])))
  Gate -> finish 0.95 (echo 0.19 0.45 5 (mix [gain 0.35 creak, after 0.55 (gain 0.8 (knock 88 0.6)), after 0.55 (gain 2 $ shape (decay 0.25) (lowpass 600 (white 17 0.4)))]))
  CastFire -> finish 0.8 (mix [shape (swell 0.07 0.55) (sweep 18 0.55 350 1500), gain 0.35 (shape (swell 0.05 0.5) (lowpass 260 (white 19 0.5))), gain 0.05 (tone 0.4 (\t -> swell 0.05 0.4 t * sin (2 * pi * (700 * t + 900 * t * t))))])
  FireBurst -> finish 0.95 (mix [gain 0.4 (knock 95 0.4), gain 2 $ shape (decay 0.5) (lowpass 750 (white 20 0.7)), gain 0.25 (shape (\t -> decay 0.6 t * (if hash 24 (ffloor (t * 400)) 0 > 0.8 then 1 else 0.1)) (highpass 1800 (white 25 0.7)))])
  -- A breath of cold air under a rising shimmer, then ice snapping shut.
  CastFrost -> finish 0.7 (mix [shape (swell 0.1 0.6) (highpass 1200 (sweep 28 0.6 1200 4200)), gain 0.12 (shape (swell 0.12 0.6) (mix [ tone 0.6 (\t -> sin (2 * pi * (f * t + 500 * t * t))) | f <- [1500, 2270, 3010] ]))])
  FrostBurst -> finish 0.85 (mix ([gain 0.3 (knock 140 0.2), gain 0.9 (shape (decay 0.12) (highpass 1600 (white 29 0.2)))]
    ++ [ after (0.3 * hash 25 k 0 ^ (2 :: Int)) (gain (0.35 - 0.02 * fromIntegral k) (bell (1900 + 2600 * hash 26 k 0) 0.35)) | k <- [0 .. 9] ]))
  -- Air rushing in, a soft clap as it closes, and a falling hum behind.
  CastBlink -> finish 0.75 (mix [shape (\t -> min 1 (t / 0.12) ^ (3 :: Int) * decay 0.18 (max 0 (t - 0.12))) (sweep 31 0.4 500 2600), after 0.11 (gain 0.5 (knock 120 0.16))
                                , after 0.1 (gain 0.16 (tone 0.4 (\t -> decay 0.35 t * sin (2 * pi * (760 * t - 600 * t * t)))))])
  -- A held chord like a wet finger on glass.
  CastSight -> finish 0.6 (shape (swell 0.25 1.1) (tone 1.1 (\t -> sum [ a * (1 + 0.4 * sin (2 * pi * 6 * t + f)) * sin (2 * pi * f * t) | (f, a) <- [(587.3, 1), (880, 0.7), (1318.5, 0.5), (2217, 0.2)] ])))
  -- A burst swallowed: a hum that sinks as it swells, and stops short.
  SpellDrunk -> finish 0.8 (mix [tone 0.55 (\t -> swell 0.4 0.55 t * (sin (2 * pi * (420 * t - 270 * t * t)) + 0.5 * sin (2 * pi * (634 * t - 410 * t * t)))), gain 0.5 (shape (swell 0.3 0.5) (lowpass 500 (white 52 0.5))), after 0.42 (gain 0.4 (bell 215 0.6))])
  -- A great bell heard backwards, then struck.
  CastRecall -> finish 0.75 (mix [tone 0.6 (\t -> (t / 0.6) ^ (3 :: Int) * sum [ a * sin (2 * pi * 220 * m * t) | (m, a) <- [(1, 1), (2.01, 0.5), (3.02, 0.3)] ]), after 0.6 (bell 220 1.3)])
  Coins -> finish 0.55 (mix [ after d (gain g (bell f 0.3)) | (d, f, g) <- [(0, 3100, 1), (0.05, 3900, 0.8), (0.085, 3450, 0.7), (0.15, 4300, 0.5), (0.2, 3250, 0.4)] ])
  Glass -> finish 0.5 (mix [bell 2100 0.35, after 0.06 (gain 0.5 (bell 2780 0.3))])
  Drink -> finish 0.7 (mix [ after (0.17 * i) (tone 0.13 (\t -> swell 0.03 0.12 t * sin (2 * pi * ((230 + 40 * i) * t + 1100 * t * t)))) | i <- [0 .. 3] ])
  Equip -> finish 0.65 (mix [gain 0.5 (shape (swell 0.05 0.2) (highpass 700 (lowpass 3000 (white 26 0.2)))), after 0.13 (gain 0.6 (mix [bell 1830 0.7, gain 0.6 (bell 2710 0.5), gain 0.4 (bell 4130 0.4)]))])
  Page -> finish 0.35 (shape (\t -> swell 0.05 0.2 t * (0.6 + 0.4 * sin (t * 160))) (highpass 1500 (white 27 0.2)))
  LevelUp -> finish 0.7 (mix [ after (0.11 * i) (bell f 1.1) | (i, f) <- zip [0 ..] [440, 554.4, 659.3, 880] ])
  Fanfare -> finish 0.75 (mix [ after d (horn f len) | (d, f, len) <- [(0, 293.7, 0.35), (0.3, 293.7, 0.2), (0.45, 392, 0.45), (0.85, 493.9, 0.4), (1.2, 587.3, 1.5), (1.2, 392, 1.5), (1.2, 293.7, 1.5)] ])
  BedDay -> finishLoop 0.5 (mix (wind 40 0.8 : [ after at (gain (0.05 + 0.07 * hash 41 k 0) (chirp k)) | k <- [0 .. 8], let at = 0.8 + fromIntegral k * 1.2 + 0.8 * hash 42 k 0 ]))
  BedNight -> finishLoop 0.4 (mix [wind 43 0.55, gain 0.06 (tone bedLength (\t -> let c = t * 2.2 - fromIntegral (ffloor (t * 2.2)) in if c < 0.45 then sin (pi * c / 0.45) * (0.5 + 0.5 * sin (2 * pi * 32 * t)) * sin (2 * pi * 4150 * t) else 0))])
  BedCrypt -> finishLoop 0.5 (mix ([ gain 0.16 (tone bedLength (\t -> sin (2 * pi * 110 * t) + 0.7 * sin (2 * pi * 110.7 * t) + 0.4 * sin (2 * pi * 164.6 * t))), gain 0.8 (highpass 140 (lowpass 260 (white 44 bedLength))) ]
    ++ [ after at (gain 0.16 (echo 0.21 0.5 5 (drip k))) | (k, at) <- zip [0 ..] [1.7, 4.4, 6.1, 9.6] ]))
  -- A low roar, and sparks snapping.
  BedHearth -> finishLoop 0.5 (mix [gain 1.6 (lowpass 220 (lowpass 500 (white 48 bedLength))), gain 0.5 (shape (\t -> let k = ffloor (t * 300) in if hash 49 k 0 > 0.975 then hash 50 k 0 else 0) (highpass 1200 (white 49 bedLength)))])
  -- A steady hiss, with single drops pattering close by.
  BedRain -> finishLoop 0.5 (mix [gain 0.5 (highpass 500 (lowpass 3200 (lowpass 4500 (white 66 bedLength)))), gain 0.4 (lowpass 500 (white 67 bedLength))
    , resonate 1500 900 (U.generate (samples bedLength) (\i -> if hash 68 i 0 > 0.9985 then 4 * hash 69 i 0 else 0))])
  where
    breath = white 28 1.8
    creak = shape (swell 0.1 0.7) (mix [gain 1 (resonate 560 70 pulses), gain 0.8 (resonate 1180 90 pulses), gain 0.4 (resonate 2300 140 pulses)])
    -- Wood sticking and slipping: pulses at a wandering low rate.
    pulses = let ph = U.postscanl' (+) 0 (tone 0.7 (\t -> (48 + 34 * sin (t * 7) + 25 * hash 29 (ffloor (t * 30)) 0) / fromIntegral sampleRate))
             in U.zipWith (\a b -> if ffloor a /= ffloor b then 1 else 0) ph (U.drop 1 ph)
    -- Noise whose brightness moves from one frequency to another and back.
    sweep seed dur lo hi =
      let n = white seed dur; a = resonate lo (lo * 0.7) n; b = resonate hi (hi * 0.6) n
      in U.generate (U.length n) (\i -> let k = sin (pi * fromIntegral i / fromIntegral (U.length n)) in a U.! i * (1 - k) + b U.! i * k)
    horn f len = lowpass 1500 (tone len (\t -> min 1 (t * 25) * min 1 ((len - t) * 8) * sum [ sin (2 * pi * f * h * t + 0.2 * sin (31 * t)) / h | h <- [1 .. 6] ]))
    echo gap k n w = mix [ after (gap * fromIntegral i) (gain (k ^ i) (if i == 0 then w else lowpass (2600 / fromIntegral i) w)) | i <- [0 .. n :: Int] ]
    drip k = tone 0.09 (\t -> decay 0.07 t * sin (2 * pi * ((900 + 500 * hash 45 k 0) * t + 3500 * t * t)))
    chirp k = let f = 2600 + 1400 * hash 46 k 0; n = 2 + ffloor (hash 47 k 0 * 3)
              in mix [ after (0.12 * fromIntegral i) (tone 0.09 (\t -> swell 0.02 0.09 t * sin (2 * pi * (f * t + 90 * sin (2 * pi * 11 * t) / 11)))) | i <- [0 .. n] ]
    wind seed g = gain g (shape (\t -> 0.55 + 0.3 * sin (t * 2 * pi / 6) + 0.15 * sin (t * 2 * pi / 2.4 + 1)) (mix [highpass 180 (lowpass 420 (white seed bedLength)), gain 0.12 (resonate 620 300 (white (seed + 1) bedLength))]))
    finishLoop peak w = let l = loopable 1 (U.take (samples bedLength) w) in U.map (* (peak / U.maximum (U.map abs l))) l

bedLength :: Float
bedLength = 13

-- Mixing -----------------------------------------------------------------------

-- | A request to play a sound: loudness, pan (-1 left .. 1 right), and speed.
data Cue = Cue { cuSound :: !Sound, cuGain, cuPan, cuRate :: !Float } deriving (Eq, Show)

data Voice = Voice { vWave :: !Wave, vPos :: !Double, vRate :: !Double, vLeft, vRight :: !Float }

-- | One-shot voices, and each ambient bed with its position and current level.
data Mixer = Mixer { mxVoices :: [Voice], _mxBeds :: [(Sound, Int, Float)] }

newMixer :: Mixer
newMixer = Mixer [] [ (s, 0, 0) | s <- [minBound .. maxBound], isBed s ]

voicesPlaying :: Mixer -> Int
voicesPlaying = length . mxVoices

-- | Start sounds, keeping at most 24 going at once (the newest win).
addCues :: [Cue] -> Mixer -> Mixer
addCues cues m = m { mxVoices = take 24 (map start cues ++ mxVoices m) }
  where
    -- Constant-power panning.
    start (Cue s g pan r) = let a = (pan + 1) * pi / 4 in Voice (wave s) 0 (realToFrac r) (g * cos a * 1.2) (g * sin a * 1.2)

-- | The next @n@ stereo frames, interleaved. Ambient beds fade towards the
-- given levels over a couple of seconds.
mixBlock :: Float -> (Sound -> Float) -> Int -> Mixer -> (U.Vector Int16, Mixer)
mixBlock volume bedLevel n (Mixer voices beds) = (U.map toInt16 total, Mixer (filter alive (map advance voices)) beds')
  where
    total = foldl (U.zipWith (+)) (U.replicate (2 * n) 0) (map renderVoice voices ++ zipWith renderBed beds beds')
    toInt16 x = round (32000 * tanh (x * volume))
    advance v = v { vPos = vPos v + fromIntegral n * vRate v }
    alive v = vPos v < fromIntegral (U.length (vWave v) - 1)
    renderVoice v = U.generate (2 * n) (\i ->
      let (f, side) = i `quotRem` 2
          p = vPos v + fromIntegral f * vRate v
          j = truncate p :: Int; k = realToFrac (p - fromIntegral j)
          w = vWave v
      in if j + 1 >= U.length w then 0
         else (U.unsafeIndex w j * (1 - k) + U.unsafeIndex w (j + 1) * k) * (if side == 0 then vLeft v else vRight v))
    fade = fromIntegral n / (1.8 * fromIntegral sampleRate) :: Float
    beds' = [ (s, (p + n) `mod` U.length (wave s), l + max (-fade) (min fade (bedLevel s - l))) | (s, p, l) <- beds ]
    renderBed (s, p, l) (_, _, l')
      | l <= 0 && l' <= 0 = U.replicate (2 * n) 0
      | otherwise = let w = wave s in U.generate (2 * n) (\i -> let f = i `quot` 2 in U.unsafeIndex w ((p + f) `mod` U.length w) * (l + (l' - l) * fromIntegral f / fromIntegral n))
