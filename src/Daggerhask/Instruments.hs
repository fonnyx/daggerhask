{-# LANGUAGE BangPatterns #-}
-- Music is performed while the game runs. Without yields, a long loop here
-- would hold up the garbage collector, and with it the picture.
{-# OPTIONS_GHC -fno-omit-yields #-}
-- | The band: synthesised instruments, and the hall that they play in. What
-- they play is in "Daggerhask.Music".
module Daggerhask.Instruments (Instrument (..), Note (..), Hall (..), perform, passLength, pitchHz) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import qualified Data.Map.Strict as M
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MU

import Daggerhask.Noise (hash)
import Daggerhask.Sound (Track)
import Daggerhask.Synth

data Instrument
  = Lute | Harp | Pizzicato                       -- ^ plucked
  | Flute | Whistle | Reed | Horn                 -- ^ blown
  | Fiddle | Viol | Strings | Cellos              -- ^ bowed; cellos play short, hard notes
  | Choir | Pipes | Organ                         -- ^ held
  | Chimes | Crystal | Bones                       -- ^ struck, but tuned
  | DeepDrum | FrameDrum | Clack | Anvil | Shaker | Stamp  -- ^ these ignore the pitch
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | When a note starts and how long it is held, in beats; its pitch in
-- semitones, with 69 for the A of 440 Hz; and how loud it is.
data Note = Note { ntWho :: !Instrument, ntAt, ntFor :: !Float, ntPitch :: !Int, ntLoud :: !Float } deriving (Eq, Show)

-- | How long echoes last, from 0 to 1, and how much of them is heard.
data Hall = Hall { hlEcho, hlWet :: !Float }

rate :: Float
rate = fromIntegral sampleRate

pitchHz :: Int -> Float
pitchHz p = 440 * 2 ** (fromIntegral (p - 69) / 12)

-- Single notes -----------------------------------------------------------------

-- | One cycle of a wave with the given strength at each overtone, which goes
-- by its number and its frequency. Those too high for the sample rate are left out.
cycleOf :: Float -> (Float -> Float -> Float) -> Wave
cycleOf f strength = U.map (/ sqrt (max 1e-9 (U.sum (U.map (^ (2 :: Int)) table) / fromIntegral cycleSize))) table
  where
    table = foldl' (U.zipWith (+)) (U.replicate cycleSize 0)
      [ U.generate cycleSize (\i -> a * sin (2 * pi * fromIntegral ((h * i + h * h * 97) `mod` cycleSize) / fromIntegral cycleSize))
      | h <- [1 .. max 1 (min 48 (floor (0.45 * rate / f)))], let a = strength (fromIntegral h) (fromIntegral h * f), a > 0.001 ]

cycleSize :: Int
cycleSize = 1024

-- | Go round a cycle at a frequency for some samples, with vibrato of a depth
-- and rate that sets in over the first half second.
turn :: Int -> Float -> Float -> Float -> Float -> Wave -> Wave
turn n f depth vib start table = U.unfoldrExactN n go (0 :: Int, start)
  where
    size = fromIntegral cycleSize
    go (!i, !p) =
      let t = fromIntegral i / rate
          p' = p + f / rate * (1 + depth * min 1 (t * 2) * sin (2 * pi * (vib * t + start)))
          x = p * size; j = truncate x; k = x - fromIntegral j
          a = U.unsafeIndex table (min (cycleSize - 1) j); b = U.unsafeIndex table (if j + 1 >= cycleSize then 0 else j + 1)
      in (a + (b - a) * k, (i + 1, if p' >= 1 then p' - 1 else p'))

-- | Swell in and die away around a held note.
bowed :: Float -> Float -> Float -> Wave -> Wave
bowed attack dur release = shape (\t -> smoothly (t / attack) * (if t < dur then 1 else smoothly (1 - (t - dur) / release)))
  where smoothly x = let y = max 0 (min 1 x) in y * y * (3 - 2 * y)

-- | A string let go at a fifth of its length: whatever leaves the end of it
-- comes back a little duller.
pluck :: Float -> Float -> Float -> Float -> Wave
pluck f rings dull dur = U.create $ do
  v <- MU.replicate n 0
  forM_ [0 .. min n whole - 1] $ \i -> MU.unsafeWrite v i (shapeAt i)
  let go !i !l !a !x
        | i >= n = pure ()
        | otherwise = do
            y <- MU.unsafeRead v (i - whole)
            let l' = (1 - dull) * y + dull * x
                a' = c * l' + l - c * a
            MU.unsafeWrite v i (g * a')
            go (i + 1) l' a' y
  go whole 0 0 0
  pure v
  where
    n = samples dur
    period = rate / f
    whole = floor (period - dull - 0.3) :: Int
    part = period - dull - fromIntegral whole
    c = (1 - part) / (1 + part)
    g = 10 ** (-3 * period / (rate * rings))
    -- A bent string, roughened a little by the finger.
    shapeAt i = let u = fromIntegral i / fromIntegral whole; bend = if u < 0.2 then u / 0.2 else (1 - u) / 0.8
                in bend - 0.5 + 0.35 * (hash 1801 i whole - 0.5)

-- | Something struck, as overtones that each fade at their own pace.
struck :: Float -> [(Float, Float, Float)] -> Float -> Wave
struck f parts dur = mix [ tone dur (\t -> a * decay t60 t * sin (2 * pi * f * m * t)) | (m, a, t60) <- parts, f * m < 0.45 * rate ]

around :: Float -> Float -> Float -> Float
around middle width x = let d = (x - middle) / width in exp (-(d * d))

-- | A note of an instrument at unit loudness, by its frequency and seconds held.
play :: Instrument -> Float -> Float -> Wave
play who f dur = case who of
  Lute -> plucked 0.9 1.7 0.5 (min 2 (dur + 0.6))
  Harp -> plucked 0.9 3 0.42 (min 3 (dur + 1.4))
  Pizzicato -> plucked 1 0.6 0.6 0.6
  Flute -> breathy 0.045 (held 0.07 0.12 (single 0.006 5.1 (\h _ -> [1, 0.32, 0.12, 0.05] `nth` h)))
  Whistle -> breathy 0.03 (held 0.02 0.05 (single 0.004 5.8 (\h _ -> [1, 0.45, 0.22, 0.08, 0.04] `nth` h)))
  -- Closed at one end, so that odd overtones are strongest.
  Reed -> held 0.05 0.1 (single 0.003 4.6 (\h x -> (if odd (round h :: Int) then 1 else 0.12) / h * (0.3 + around 1100 700 x)))
  Horn -> let dark = single 0.002 4.5 (\h _ -> 0.5 ** (h - 1)); bright = single 0.002 4.5 (\h _ -> 0.8 ** (h - 1))
          in held 0.09 0.18 (\len -> U.izipWith (\i a b -> let t = fromIntegral i / rate; k = 0.65 * min 1 (t * 5) * exp (-t * 0.8) in a * (1 - k) + b * k) (dark len) (bright len))
  Fiddle -> held 0.06 0.1 (single 0.007 5.4 (\h x -> (0.25 + around 480 200 x + 0.8 * around 1100 400 x + 0.6 * around 2700 900 x) / h))
  Viol -> held 0.1 0.18 (single 0.005 4.7 (\h x -> (0.3 + around 260 150 x + 0.7 * around 700 300 x + 0.25 * around 1700 600 x) / h))
  Strings -> held 0.7 1.1 (several 0.003 (\h x -> 1 / h / (1 + (x / 1300) ^ (2 :: Int))))
  Cellos -> shape (\t -> min 1 (t / 0.008) * decay 0.42 t) (single' 0.45 0 1 (\h x -> 1 / h / (1 + (x / 1500) ^ (2 :: Int))))
  -- Voices singing "oo".
  Choir -> held 0.5 0.9 (several 0.006 (\h x -> (0.1 + 1.4 * around 380 170 x + 0.5 * around 800 200 x + 0.12 * around 2500 500 x) / sqrt h))
  Pipes -> held 0.3 0.5 (several 0.0015 (\h x -> (0.3 + around 700 350 x + 0.5 * around 1500 500 x) / h))
  Organ -> held 0.05 0.25 (several 0.001 (\h _ -> [1, 0.7, 0.25, 0.45, 0.05, 0.2, 0, 0.22] `nth` h))
  Chimes -> gain 0.55 (struck f [(1, 1, 3.2), (1.003, 0.6, 2.6), (2.76, 0.28, 1.4), (5.4, 0.08, 0.6)] 3.2)
  Crystal -> gain 0.5 (struck f [(1, 1, 1.9), (2.01, 0.4, 1.3), (3.02, 0.3, 0.9), (4.17, 0.18, 0.5), (6.8, 0.07, 0.25)] 2)
  Bones -> mix [struck f [(1, 0.8, 0.32), (3.93, 0.3, 0.12), (9.1, 0.1, 0.05)] 0.4, gain 0.5 (shape (decay 0.02) (resonate 2300 700 (white 81 0.05)))]
  DeepDrum -> mix [tone 1 (\t -> 0.95 * decay 0.85 t * sin (2 * pi * (58 * t + 1.5 * (1 - exp (-t * 22))))), gain 0.9 (shape (decay 0.09) (lowpass 500 (white 82 0.15)))]
  FrameDrum -> mix [struck 175 [(1, 0.6, 0.28), (1.59, 0.35, 0.18), (2.3, 0.2, 0.1)] 0.35, gain 0.5 (shape (decay 0.06) (lowpass 2600 (white 83 0.12)))]
  Clack -> mix [struck 840 [(1, 0.5, 0.09), (2.7, 0.4, 0.05)] 0.12, gain 0.8 (shape (decay 0.02) (resonate 1900 500 (white 84 0.06)))]
  Anvil -> gain 0.5 (struck 610 [(1, 0.6, 0.7), (1.47, 0.6, 0.9), (2.09, 0.5, 0.5), (3.83, 0.5, 0.3), (5.9, 0.4, 0.15)] 1)
  Shaker -> gain 0.5 (shape (\t -> min 1 (t / 0.015) * decay 0.09 t) (highpass 3500 (white 85 0.12)))
  Stamp -> mix [struck 92 [(1, 0.8, 0.16), (2.4, 0.3, 0.07)] 0.2, gain 0.6 (shape (decay 0.05) (lowpass 800 (white 86 0.1)))]
  where
    plucked g rings dull len = shape (\t -> min 1 (t / 0.002) * min 1 (max 0 (len - t) / 0.12)) (gain g (pluck f (rings * (220 / max 110 f) ** 0.35) dull len))
    nth xs h = case drop (round h - 1) xs of (a : _) -> a; [] -> 0 :: Float
    held attack release w = gain 0.32 (bowed attack dur release (w (dur + release)))
    single depth vib spectrum len = single' len depth vib spectrum
    single' len depth vib spectrum = turn (samples len) f depth vib 0.13 (cycleOf f spectrum)
    -- Three players, never quite together.
    several depth spectrum len = let table = cycleOf f spectrum
                                 in gain 0.58 (mix [ turn (samples len) (f * k) depth v p table | (k, v, p) <- [(1, 4.3, 0.1), (1.0035, 5, 0.45), (0.9968, 5.6, 0.8)] ])
    breathy k w = mix [w, gain (0.32 * k * 14) (bowed 0.03 dur 0.1 (resonate (1.5 * f) (0.5 * f) (white 87 (dur + 0.1))))]

-- The band --------------------------------------------------------------------

-- | Where everyone sits, from left to right; how loud they are; and how much
-- of them reaches the far wall.
seat :: Instrument -> (Float, Float, Float)
seat who = case who of
  Lute -> (-0.25, 1.15, 0.5); Harp -> (0.4, 1.05, 0.7); Pizzicato -> (0.3, 1.3, 0.5)
  Flute -> (0.15, 0.8, 0.9); Whistle -> (0.25, 0.6, 0.6); Reed -> (-0.15, 0.85, 0.8); Horn -> (-0.3, 1, 1)
  Fiddle -> (-0.2, 0.7, 0.7); Viol -> (0.2, 0.95, 0.8); Strings -> (0, 0.42, 0.9); Cellos -> (0.15, 1.1, 0.4)
  Choir -> (0, 0.5, 1.1); Pipes -> (-0.1, 0.45, 0.6); Organ -> (0, 0.4, 1)
  Chimes -> (0.5, 0.7, 1.1); Crystal -> (-0.5, 0.9, 1); Bones -> (-0.3, 1, 0.6)
  DeepDrum -> (0, 1.15, 0.5); FrameDrum -> (0.25, 1, 0.5); Clack -> (-0.4, 0.95, 0.6); Anvil -> (0.45, 0.35, 0.8); Shaker -> (0.4, 0.4, 0.3); Stamp -> (-0.1, 0.9, 0.3)

-- | How many frames a pass of some beats takes, at so many beats a minute.
passLength :: Float -> Int -> Int
passLength pace beats = round (fromIntegral beats * 60 / pace * rate)

-- | Play notes as a loop of so many frames. What is still ringing at the end
-- carries on over the beginning, so that nobody can hear the join.
perform :: Hall -> Float -> Int -> Float -> [Note] -> Track
perform _ _ n _ [] = U.replicate (2 * n) 0
perform (Hall echo wet) pace n loudness notes = level (hallway echo wet n (U.create (playAll (\(_, g, w) -> g * w))) (dry (-1)) (dry 1))
  where
    -- Everyone plays the same note alike, so each is worked out only once.
    known = M.fromList [ (k, play who (pitchHz p) (fromIntegral d / 50)) | k@(who, p, d) <- map kind notes ] :: M.Map (Instrument, Int, Int) Wave
    kind (Note who _ long p _) = (who, if who >= DeepDrum then 0 else p, if who >= Chimes then 0 else round (long * 60 / pace * 50) :: Int)
    dry side = U.create (playAll (\(pan, g, _) -> g * cos ((side * pan + 1) * pi / 4) * 1.414))
    playAll :: ((Float, Float, Float) -> Float) -> ST s (MU.MVector s Float)
    playAll share = do
      out <- MU.replicate n 0
      forM_ (zip [0 ..] notes) $ \(i, note) -> do
        let w = M.findWithDefault U.empty (kind note) known
            g = ntLoud note * share (seat (ntWho note))
            -- Nobody is exactly on the beat, but drummers are close.
            late = (if ntWho note >= DeepDrum then 0.004 else 0.014) * hash 1802 i 0
            from = round ((ntAt note * 60 / pace + late) * rate) :: Int
            go !k !j | k >= U.length w = pure ()
                     | j >= n = go k (j - n)
                     | otherwise = MU.unsafeRead out j >>= \x -> MU.unsafeWrite out j (x + g * U.unsafeIndex w k) >> go (k + 1) (j + 1)
        when (g > 0) (go 0 (from `mod` n))
      pure out
    -- Bring it to a loudness, leaning on whatever sticks out.
    level w = let rms = sqrt (U.sum (U.map (\x -> x * x) w) / fromIntegral (2 * n)); k = loudness / max 1e-6 rms
              in U.map (\x -> round (32000 * 0.85 * tanh (k * x / 0.85))) w

-- | Add echoes to the left and right, and interleave them. Everything goes
-- round and round, so the echoes at the start are those of the end.
hallway :: Float -> Float -> Int -> Wave -> Wave -> Wave -> Wave
hallway echo wet n send left right = U.generate (2 * n) (\i -> let (j, side) = i `quotRem` 2 in if side == 0 then ends l left j else ends r right j)
  where
    ends w d j = U.unsafeIndex d j + wet * 0.12 * U.unsafeIndex w j
    -- Rumble would only fill the hall with mud.
    thin = highpass 160 send
    l = walls 0; r = walls 13
    walls off = foldl' (\w k -> smear (k + off) w) (foldl' (U.zipWith (+)) (U.replicate n 0) [ comb (k + off) thin | k <- [558, 594, 638, 678, 711, 746] ]) [278, 220, 170]
    keep = 0.7 + 0.24 * echo
    warm = min n (samples 4)
    -- One bounce between two walls, duller every time.
    comb len w = U.create $ do
      out <- MU.replicate n 0
      line <- MU.replicate len 0
      let go !i !p !low
            | i >= n = pure ()
            | otherwise = do
                y <- MU.unsafeRead line p
                let low' = y * 0.7 + low * 0.3
                MU.unsafeWrite line p (U.unsafeIndex w (if i < 0 then i + n else i) + keep * low')
                when (i >= 0) (MU.unsafeWrite out i y)
                go (i + 1) (if p + 1 >= len then 0 else p + 1) low'
      go (negate warm) 0 (0 :: Float)
      pure out
    smear len w = U.create $ do
      out <- MU.replicate n 0
      line <- MU.replicate len 0
      let go !i !p
            | i >= n = pure ()
            | otherwise = do
                y <- MU.unsafeRead line p
                let x = U.unsafeIndex w (if i < 0 then i + n else i)
                MU.unsafeWrite line p (x + 0.5 * y)
                when (i >= 0) (MU.unsafeWrite out i (y - x))
                go (i + 1) (if p + 1 >= len then 0 else p + 1)
      go (negate warm) 0
      pure out
