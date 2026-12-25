-- | The soundtrack: a theme for each land, kind of crypt and tavern, arranged
-- for the time of day, and something to go over each of them in a fight. Tunes
-- are written out below; "Daggerhask.Instruments" plays them.
module Daggerhask.Music
  ( Piece (..), Hour (..), hourAt, pieces, pieceName, kin, reel
  , Conductor (..), newConductor, conduct
    -- * The scores
  , Air (..), airFor, tuneOf, barsOf, scaleOf, notesOf, battleOf
  ) where

import Data.Char (isDigit)
import Data.List (groupBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import Text.Read (readMaybe)

import Daggerhask.Instruments
import Daggerhask.Province (Land (..))
import Daggerhask.Sound (Reel (..))
import Daggerhask.Texture (Theme (..))
import Daggerhask.World (timeOfDay)

data Hour = Dawn | Day | Dusk | Night deriving (Eq, Show, Enum, Bounded)

data Piece
  = Abroad !Land !Hour
  | Below !Theme
  | AtInn !Int !Bool   -- ^ which settlement's tavern, and whether it is busy
  deriving (Eq, Show)

-- | Night is when the game says so; see 'Daggerhask.Game.isNight'.
hourAt :: Double -> Hour
hourAt clock | h < 5.5 || h > 20 = Night
             | h < 7.5 = Dawn
             | h > 18 = Dusk
             | otherwise = Day
  where h = snd (timeOfDay clock) / 60

-- | Every piece, though only as many taverns as there are dances.
pieces :: [Piece]
pieces = [ Abroad l h | l <- [minBound .. maxBound], h <- [minBound .. maxBound] ] ++ map Below [minBound .. maxBound]
  ++ [ AtInn i busy | i <- [0 .. length dances - 1], busy <- [False, True] ]

pieceName :: Piece -> String
pieceName p = case p of
  Abroad l h -> show l ++ "-" ++ show h
  Below t -> "Crypt-" ++ show t
  AtInn i busy -> "Tavern-" ++ show i ++ (if busy then "-Evening" else "-Day")

-- | Pieces of the same kin are as long as each other and have the same bars
-- and chords, so one can turn into another as the hour changes.
kin :: Piece -> String
kin p = case p of Abroad l _ -> show l; _ -> pieceName p

-- | Perform a piece. This takes a second or more, so it is done in the background.
reel :: Piece -> Reel
reel p = Reel (pieceName p) (kin p) (perform hall (aiPace air) (n * passes) 0.1 (notesOf p)) fight (n * rests)
  where
    air = airFor p
    n = passLength (aiPace air) (aiMetre air * length (aiChords air))
    passes = length (arrangement p)
    fight = case battleOf p of [] -> U.empty; notes -> perform hall { hlWet = 0.6 * hlWet hall } (aiPace air) n 0.12 notes
    -- Even the best tune is better for a rest.
    rests = case p of Below _ -> 2; _ -> 1
    hall = case p of
      Abroad Fen _ -> Hall 0.7 0.8; Abroad Highland _ -> Hall 0.85 0.9; Abroad _ _ -> Hall 0.6 0.6
      Below Rootbound -> Hall 0.6 0.7; Below _ -> Hall 1 1.1
      AtInn _ _ -> Hall 0.1 0.4

-- Who decides what is played ----------------------------------------------------

-- | What is being played, what might be next and for how many seconds it has
-- been wanted, and seconds left of the music for a fight.
data Conductor = Conductor { cnPiece :: Maybe Piece, cnNext :: Maybe Piece, cnWaited, cnHeat :: !Float } deriving (Eq, Show)

newConductor :: Conductor
newConductor = Conductor Nothing Nothing 0 0

-- | Keep up with where the player is and whether there is a fight. Borders
-- between lands are ragged, so the music changes only once somebody has been
-- over one for a while; and a fight is not over until it has been quiet.
conduct :: Float -> Maybe Piece -> Bool -> Conductor -> Conductor
conduct dt wanted fighting c
  | wanted == cnPiece c = c' { cnNext = Nothing, cnWaited = 0 }
  | not border || waited > 6 = c' { cnPiece = wanted, cnNext = Nothing, cnWaited = 0 }
  | otherwise = c' { cnNext = wanted, cnWaited = waited }
  where
    c' = c { cnHeat = if fighting then 4 else max 0 (cnHeat c - dt) }
    waited = if fmap kin wanted == fmap kin (cnNext c) then cnWaited c + dt else 0
    border = case (cnPiece c, wanted) of (Just (Abroad a _), Just (Abroad b _)) -> a /= b; _ -> False

-- Tunes ----------------------------------------------------------------------

-- | A tune and its harmony. Everything is in steps of the scale, so that a
-- change of scale changes the mood and not the tune. Chords are one to a bar,
-- by the step they stand on. In tunes, 1 to 7 are the steps, with ' for an
-- octave up and , for one down; - is a rest; a length in beats follows a
-- colon; and bars end with |.
data Air = Air
  { aiTonic :: !Int      -- ^ in semitones, like 'ntPitch'
  , aiScale :: [Int]     -- ^ seven steps, in semitones above the tonic
  , aiMetre :: !Int      -- ^ beats in a bar
  , aiPace :: !Float     -- ^ beats a minute
  , aiChords :: [Int]
  , aiTune :: String
  }

-- | The old scales from the brightest to the darkest, each with one more step flat.
scales :: [[Int]]
scales = [ [0, 2, 4, 6, 7, 9, 11], [0, 2, 4, 5, 7, 9, 11], [0, 2, 4, 5, 7, 9, 10], [0, 2, 3, 5, 7, 9, 10], [0, 2, 3, 5, 7, 8, 10], [0, 1, 3, 5, 7, 8, 10] ]

airFor :: Piece -> Air
airFor p = case p of
  Abroad land hour ->
    -- It darkens by a scale at dusk, and by another at night, but for the
    -- fens, which are as dark as can be already.
    let mode k = scales !! min 5 (k + (case hour of Dusk -> 1; Night -> 2; _ -> 0))
    in case land of
      Vale -> Air 62 (mode 1) 3 84
        [1, 1, 4, 1, 6, 4, 5, 5, 1, 1, 4, 1, 6, 4, 5, 1, 6, 6, 3, 4, 2, 4, 5, 5, 1, 1, 4, 1, 6, 4, 5, 1]
        "5:2 6 | 5 3:2 | 4:1.5 5:.5 6 | 5:3 | 1':2 7 | 6 4:2 | 5 4 2 | 2:2 - | \
        \5:2 6 | 5 3:2 | 4:1.5 5:.5 6 | 1':3 | 1' 2' 1' | 6:2 4 | 2 4 7, | 1:2 - | \
        \1' 6 1' | 3':2 2' | 7:2 5 | 6:3 | 4 6 2' | 1':2 6 | 5:1.5 6:.5 7 | 2':2 - | \
        \3':2 2' | 1' 5:2 | 6:1.5 5:.5 4 | 5:3 | 3 5 1' | 1':2 6 | 5 4 2 | 1:3"
      Woods -> Air 64 (mode 3) 6 170
        [1, 7, 1, 4, 1, 7, 5, 1, 1, 7, 1, 4, 3, 7, 5, 1, 4, 4, 1, 1, 3, 3, 7, 7, 1, 7, 1, 4, 1, 5, 1, 1]
        "1:2 2 3:2 5 | 4:3 2:3 | 3:2 4 5:2 1' | 6:6 | 5:2 3 1:2 3 | 2:2 4 7,:3 | 2:3 5,:2 7, | 1:5 - | \
        \1:2 2 3:2 5 | 4:3 2:3 | 3:2 4 5:2 1' | 6:6 | 3':2 2' 7:2 5 | 4:3 2:2 1 | 2:3 7,:3 | 1:5 - | \
        \6:2 1' 6:2 4 | 6:3 5:3 | 5:2 1' 5:2 3 | 5:6 | 7:2 5 3:2 5 | 7:3 1':3 | 2':2 7 4:2 7 | 2':5 - | \
        \1':2 5 3:2 5 | 4:3 2:3 | 3:2 4 5:2 1' | 6:6 | 5:3 3:3 | 2:3 7,:3 | 1:6 | -:6"
      Heath -> Air 57 (mode 4) 4 66
        [1, 1, 7, 1, 6, 7, 1, 1, 4, 1, 4, 1, 6, 7, 5, 5, 1, 7, 6, 7, 1, 1]
        "1:3 5, | 1 2 3:2 | 4:1.5 3:.5 2:2 | 1:4 | 1':3 7 | 5 4 2:2 | 3:1.5 2:.5 1:2 | -:4 | \
        \4:2 6:2 | 5:3 3 | 4 6 1':2 | 5:4 | 6:2 1':2 | 2':2 7:2 | 5:1.5 7:.5 2':2 | 5:3 - | \
        \1':2 5:2 | 4:3 2 | 3 1 6,:2 | 2:2 7,:2 | 1:4 | -:4"
      Fen -> Air 60 (mode 5) 5 60
        [1, 1, 2, 1, 4, 2, 1, 6, 7, 2, 1, 2, 1, 1]
        "1:3 2:2 | 3:2 2 1:2 | 4:3 2:2 | 1:5 | 4:2 6 1':2 | 6:3 4:2 | 5:3 3:2 | \
        \1':3 6:2 | 2':2 7 4:2 | 4 3 2:3 | 1:5 | 6,:2 2:3 | 1:5 | -:5"
      Highland -> Air 55 (mode 0) 4 58
        [1, 2, 1, 2, 6, 2, 5, 1, 3, 6, 2, 5, 1, 2, 6, 2, 1, 1]
        "1 5:3 | 6:3 5:.5 4:.5 | 5:3 3 | 2:4 | 1' 3:3 | 4:2 6:2 | 5:1.5 7:.5 2':2 | 1':4 | 7:2 5:2 | \
        \6 1' 3':2 | 2':3 6 | 7:2 2':2 | 3':2 1' 5 | 6:2 4:2 | 3:3 6, | 2:4 | 1:4 | -:4"
  -- The hum of a crypt is on A and E, so every scale here has both.
  Below theme -> case theme of
    Veldrane -> Air 57 [0, 2, 3, 5, 7, 8, 11] 4 56
      [1, 1, 4, 1, 6, 4, 5, 5, 1, 6, 4, 5, 1, 2, 5, 1]
      "1:3 7, | 1:2 3:2 | 4:2 6:2 | 5:4 | 6:3 5 | 4:2 1:2 | 2:3 7, | 5,:4 | \
      \1':3 7 | 6:2 3:2 | 4 6 1':2 | 7:4 | 1':2 5:2 | 4:3 2 | 2:2 7,:2 | 1:4"
    Ossuary -> Air 64 [0, 1, 3, 5, 7, 8, 10] 4 72
      [1, 1, 2, 1, 1, 7, 2, 1, 4, 4, 1, 1, 6, 7, 2, 2, 1, 2, 1, 1]
      "1 1:.5 2:.5 3 1 | 5 4:.5 3:.5 1:2 | 2 2:.5 4:.5 6 4 | 3 2:.5 2:.5 1:2 | 1 3:.5 4:.5 5 3 | 4 2 7,:2 | 6 4:.5 2:.5 4:2 | 1:4 | \
      \4 4:.5 6:.5 1' 6 | 1':2 4:2 | 5 5:.5 3:.5 1 3 | 5:4 | 1' 6:.5 3:.5 6:2 | 7 4:.5 2:.5 4:2 | 6 4 2:2 | 2:2 -:2 | \
      \1 1:.5 2:.5 3 1 | 4 2:.5 4:.5 2:2 | 1:4 | -:4"
    Rootbound -> Air 57 [0, 2, 3, 6, 7, 8, 10] 7 168
      [1, 1, 1, 1, 5, 5, 1, 1, 6, 6, 1, 1, 5, 5, 1, 1, 3, 3, 6, 6, 2, 2, 1, 1, 5, 6, 1, 1]
      "1:2 3:2 5:3 | 4:2 3:2 1:3 | 1:2 3:2 6:3 | 5:7 | 5:2 7:2 2':3 | 7:4 5:3 | 3:2 2:2 1:3 | 1:7 | \
      \1':2 6:2 3:3 | 6:4 3:3 | 5:2 4:2 3:3 | 5:7 | 2':2 7:2 5:3 | 7:4 2:3 | 3:2 2:2 1:3 | -:7 | \
      \7:2 5:2 3:3 | 5:4 7:3 | 1':2 6:2 1':3 | 3':7 | 4:2 2:2 4:3 | 2:7 | 5:2 4:2 3:3 | 1:7 | \
      \2:4 7,:3 | 1:4 6,:3 | 1:7 | -:7"
    Barrow -> Air 52 [0, 2, 3, 5, 7, 9, 10] 4 50
      [1, 1, 7, 1, 4, 4, 1, 1, 3, 7, 4, 1, 7, 1]
      "1:4 | 5:3 4 | 4:2 2:2 | 1:4 | 4:3 6 | 1':4 | 5:2 3:2 | 5:4 | 7:3 5 | 4:2 2:2 | 6:2 4:2 | 3:2 1:2 | 2:3 7, | 1:4"
    Drowned -> Air 57 [0, 2, 4, 6, 7, 9, 10] 6 150
      [1, 1, 2, 2, 1, 1, 5, 5, 6, 6, 2, 2, 5, 5, 1, 1, 7, 7, 1, 1, 6, 6, 2, 2, 1, 2, 1, 1]
      "5:6 | 3:4 5:2 | 6:6 | 4:6 | 3:4 1:2 | 5:6 | 7:4 5:2 | 2:6 | 3:4 6:2 | 1':6 | 6:4 4:2 | 2:6 | 2':4 7:2 | 5:6 | 3:6 | -:6 | \
      \2':4 7:2 | 2:6 | 5:4 3:2 | 1':6 | 1':4 6:2 | 3:6 | 4:4 6:2 | 2':6 | 1':4 5:2 | 4:6 | 3:6 | -:6"
    Mine -> Air 64 [0, 1, 4, 5, 7, 8, 10] 5 92
      [1, 1, 2, 1, 4, 4, 2, 1, 7, 7, 1, 1, 2, 4, 7, 1, 1, 2, 1, 1]
      "1 2 3:3 | 5:2 4 3:2 | 4 6 4:3 | 3:5 | 4 6 1':3 | 6:2 4:3 | 6 4 2:3 | 1:5 | 7 4 2:3 | 4:2 7:3 | 5 3 5:3 | 3:5 | \
      \2' 6 4:3 | 1':2 6:3 | 7 4 2:3 | 3:5 | 1 2 3:3 | 4:2 2:3 | 1:5 | -:5"
  -- Neighbours know the same dances, but in other keys. By day somebody is
  -- picking one out slowly.
  AtInn town busy ->
    let (tonic, mode, metre, pace, chords, tune) = dances !! (town `mod` length dances)
    in Air (tonic + [0, 2, -3, 3, -1] !! ((town `div` length dances) `mod` 5)) (scales !! mode) metre (if busy then pace else 0.55 * pace) chords tune

-- | A jig, a reel, an old waltz and a polka: tonic, scale, metre, pace, chords and tune.
dances :: [(Int, Int, Int, Float, [Int], String)]
dances =
  [ (67, 1, 6, 330, [1, 1, 4, 5, 1, 1, 5, 1, 6, 3, 4, 1, 2, 1, 5, 1]
    , "1 3 5 1' 5 3 | 5 3 1 3 5 3 | 4 6 1' 6 4 6 | 5 4 2 7, 2 5, | 1 3 5 1' 5 3 | 5 6 5 3 1 3 | 2 4 2 7, 5, 7, | 1:3 1:2 - | \
      \1' 6 1' 3':2 1' | 7 5 7 5:2 3 | 4 6 1' 6 4 6 | 5 3 1 5:2 3 | 2 4 6 4 6 2' | 1' 5 3 1:2 3 | 4 2 7, 5, 7, 2 | 1:3 1:2 -")
  , (62, 3, 8, 380, [1, 1, 7, 7, 1, 1, 7, 1, 1, 1, 4, 1, 3, 7, 5, 1]
    , "1:2 5, 1 3 1 5 3 | 4 3 2 1 3:2 1:2 | 7,:2 2 7, 4 2 7, 2 | 2 4 5 4 2 7, 5,:2 | 1:2 5, 1 3 1 5 3 | 1' 7 5 4 3 5 4 3 | 2 3 4 2 7, 2 5, 7, | 1:2 1 2 1:3 - | \
      \1':2 5 1' 3' 1' 2' 1' | 7 5 4 5 3:2 5:2 | 6:2 4 6 1' 6 4 6 | 5 4 3 1 3:2 5:2 | 7:2 5 7 3' 7 5 3 | 4 5 4 2 7, 2 4 2 | 5:2 2 5 7 5 4 2 | 1:2 1 2 1:3 -")
  , (69, 2, 3, 150, [1, 5, 6, 3, 4, 1, 5, 5, 1, 5, 6, 3, 4, 1, 5, 1]
    , "3:2 4 | 2:2 5, | 1 3 6 | 5:3 | 6:1.5 5:.5 4 | 3 5 3 | 2:2 3 | 2:3 | \
      \3:2 4 | 5:2 7 | 1':2 6 | 5:2 3 | 4 6 1' | 5:2 3 | 2 4 7, | 1:3")
  , (65, 1, 4, 250, [1, 1, 5, 5, 1, 1, 5, 1, 4, 1, 5, 1, 4, 1, 5, 1]
    , "1 3 5 3 | 1' 5 3:2 | 2 4 7 4 | 2' 7 5:2 | 1 3 5 3 | 1' 3' 1' 5 | 7 5 4 2 | 1:2 1:2 | \
      \6 4 6 1' | 5 3 5:2 | 4 2 4 5 | 3 1 3:2 | 6 4 6 1' | 3' 1' 5 3 | 2 4 2 7, | 1:2 1:2") ]

-- | When each note of a tune starts, how long it is and which step it is on,
-- from 0; and whether every bar is full.
tuneOf :: Air -> [(Float, Float, Int)]
tuneOf air = concat (zipWith place [0 ..] (barsOf air))
  where place i bar = [ (fromIntegral (i * aiMetre air) + at, long, d) | (at, (long, Just d)) <- zip (scanl (+) 0 (map fst bar)) bar ]

-- | The bars of a tune, as lengths and steps. A rest has no step.
barsOf :: Air -> [[(Float, Maybe Int)]]
barsOf = map (map token . filter (/= "|")) . groupBy (\_ b -> b /= "|") . words . aiTune
  where
    token t = case break (== ':') t of
      (name, long) -> (if null long then 1 else fromMaybe 0 (readMaybe (fill (drop 1 long))), step name)
    fill s = if take 1 s == "." then '0' : s else s
    step name = case span isDigit name of
      ([d], marks) -> Just (fromEnum d - fromEnum '1' + 7 * sum [ if m == '\'' then 1 else -1 | m <- marks ])
      _ -> Nothing

-- | The pitches of an air's scale, as semitones above C.
scaleOf :: Air -> [Int]
scaleOf air = [ (aiTonic air + s) `mod` 12 | s <- aiScale air ]

pitch :: Air -> Int -> Int
pitch air d = aiTonic air + aiScale air !! (d `mod` 7) + 12 * (d `div` 7)

-- | A chord in steps, leaving out a fifth that would be sour.
chord :: Air -> Int -> [Int]
chord air root = [r, r + 2] ++ [ r + 4 | pitch air (r + 4) - pitch air r == 7 ] where r = root - 1

-- Parts ----------------------------------------------------------------------

-- | What one player does with an air, from beginning to end.
type Part = Air -> [Note]

beatsIn :: Air -> Int
beatsIn air = aiMetre air * length (aiChords air)

-- | Each bar's number, first beat and chord.
harmony :: Air -> [(Int, Float, [Int])]
harmony air = [ (i, fromIntegral (i * aiMetre air), chord air c) | (i, c) <- zip [0 ..] (aiChords air) ]

-- | Play only in some bars.
within :: (Int -> Bool) -> Part -> Part
within wanted part air = [ n | n <- part air, wanted (floor (ntAt n / fromIntegral (aiMetre air))) ]

-- | Of every so many bars, only those from one to another.
bars :: Int -> Int -> Int -> Part -> Part
bars from to every = within (\i -> let k = i `mod` every in k >= from && k <= to)

-- | The tune, some octaves up, leaning on the first beat of a bar and into
-- the middle of every four.
sing :: Instrument -> Int -> Float -> Part
sing who up loud air = [ Note who at (long * 0.96) (pitch air (d + 7 * up)) (loud * lean at) | (at, long, d) <- tuneOf air ]
  where
    lean at = let spot = at / fromIntegral (aiMetre air); bar = floor spot :: Int; into = spot - fromIntegral bar
              in (if into < 0.01 then 1 else 0.85) * (0.86 + 0.14 * sin (pi * (fromIntegral (bar `mod` 4) + into) / 4))

-- | Go along below the tune, on the nearest step of the chord that is at least a third down.
shadow :: Instrument -> Int -> Float -> Part
shadow who up loud air =
  [ Note who at (long * 0.96) (pitch air (under + 7 * up)) loud
  | (at, long, d) <- tuneOf air, let c = map (`mod` 7) (chord air (aiChords air !! (floor (at + 0.01) `div` aiMetre air)))
  , under <- take 1 [ e | e <- [d - 2, d - 3 ..], e `mod` 7 `elem` c ] ]

-- | Hold the chords, close to one place so that no voice has far to go. The
-- place is in steps from the tonic.
hold :: Instrument -> Int -> Float -> Part
hold who base loud air = concatMap spell (groupBy (\(_, _, a) (_, _, b) -> a == b) (harmony air))
  where
    spell run = case run of
      (_, at, c) : _ -> [ Note who at (fromIntegral (length run * aiMetre air) - 0.2) (pitch air (near s)) loud | s <- c ]
      [] -> []
    near s = base + (s - base) `mod` 7

-- | The tonic without end, and its fifth wherever that does not rub against the chord.
drone :: Instrument -> Int -> Float -> Part
drone who up loud air = spread 0 (const True) ++ spread 7 (\c -> and [ (pitch air s - aiTonic air - 7) `mod` 12 `notElem` [1, 11] | s <- c ])
  where
    spread above fits = [ Note who at (fromIntegral (length run * aiMetre air) - 0.2) (aiTonic air + 12 * up + above) loud
                        | run@((_, at, c) : _) <- groupBy (\(i, _, a) (j, _, b) -> i `div` 4 == j `div` 4 && fits a == fits b) (harmony air), fits c ]

-- | A pattern spread evenly over every bar, or over as many as there are
-- patterns in turn. Digits count up the notes of the chord from the root.
ripple :: Instrument -> Int -> Float -> [String] -> Part
ripple who up loud patterns air =
  [ Note who (at + fromIntegral k * slot) (slot * 1.5) (pitch air (ladder c !! n + 7 * up)) (loud * (if k == 0 then 1 else 0.8))
  | (i, at, c) <- harmony air, let pat = patterns !! (i `mod` length patterns), let slot = fromIntegral (aiMetre air) / fromIntegral (length pat)
  , (k, ch) <- zip [0 :: Int ..] pat, isDigit ch, let n = fromEnum ch - 48 ]
  where ladder c = [ s `mod` 7 + 7 * o + (if s `mod` 7 < head' c `mod` 7 then 7 else 0) | o <- [0 ..], s <- c ]
        head' = foldr const 0

-- | The root of the chord at the start of each bar, held for part of it.
ground :: Instrument -> Int -> Float -> Float -> Part
ground who up part loud air = [ Note who at (part * fromIntegral (aiMetre air)) (pitch air (r `mod` 7 + 7 * up)) loud | (_, at, r : _) <- harmony air ]

-- | While the tune holds a long note, climb the chord behind it.
answer :: Instrument -> Int -> Float -> Part
answer who up loud air =
  [ Note who (at + long * (0.4 + 0.18 * fromIntegral k)) (long * 0.3) (pitch air (s + 7 * up)) (loud * (1 - 0.15 * fromIntegral k))
  | (at, long, _) <- tuneOf air, long >= 0.7 * fromIntegral (aiMetre air), let c = chord air (aiChords air !! (floor at `div` aiMetre air))
  , (k, s) <- zip [0 :: Int ..] (take 3 (c ++ map (+ 7) c)) ]

-- | Drums, by letter: a pattern for each bar in turn.
beat :: Float -> [String] -> Part
beat loud patterns air =
  [ Note who (at + fromIntegral k * slot) slot 60 (loud * (if k == 0 then 1 else 0.75 + 0.1 * fromIntegral ((k + i) `mod` 3)))
  | (i, at, _) <- harmony air, let pat = patterns !! (i `mod` length patterns), let slot = fromIntegral (aiMetre air) / fromIntegral (length pat)
  , (k, ch) <- zip [0 :: Int ..] pat, Just who <- [lookup ch kit] ]
  where kit = [('D', DeepDrum), ('t', FrameDrum), ('k', Clack), ('a', Anvil), ('s', Shaker), ('S', Stamp)]

-- | A driving figure, in steps above the root of each chord. A fifth that
-- would be sour becomes an octave.
drive :: Instrument -> Int -> Float -> [String] -> Part
drive who up loud patterns air =
  [ Note who (at + fromIntegral k * slot) (slot * 0.9) (pitch air (r `mod` 7 + sweet r (fromEnum ch - 48) + 7 * up)) (loud * (if k == 0 then 1 else 0.8))
  | (i, at, r : _) <- harmony air, let pat = patterns !! (i `mod` length patterns), let slot = fromIntegral (aiMetre air) / fromIntegral (length pat)
  , (k, ch) <- zip [0 :: Int ..] pat, isDigit ch ]
  where sweet r s = if s == 4 && pitch air (r + 4) - pitch air r /= 7 then 7 else s

-- | Blows on the whole chord, wherever a pattern has an x.
stab :: Instrument -> Int -> Float -> [String] -> Part
stab who base loud patterns air =
  [ Note who (at + fromIntegral k * slot) (slot * 1.6) (pitch air (base + (s - base) `mod` 7)) loud
  | (i, at, c) <- harmony air, let pat = patterns !! (i `mod` length patterns), let slot = fromIntegral (aiMetre air) / fromIntegral (length pat)
  , (k, 'x') <- zip [0 :: Int ..] pat, s <- c ]

-- Arrangements ---------------------------------------------------------------

notesOf, battleOf :: Piece -> [Note]
notesOf p = concat (zipWith later [0 ..] (arrangement p))
  where
    air = airFor p
    later k parts = [ n { ntAt = ntAt n + fromIntegral (k * beatsIn air :: Int) } | part <- parts, n <- part air ]
battleOf p = concatMap ($ airFor p) (battle p)

-- | Who plays what, each time through the tune.
arrangement :: Piece -> [[Part]]
arrangement p = case p of
  Abroad Vale Dawn ->
    [ [hold Strings 0 0.5, ripple Harp 0 0.5 ["0.2...", "1.3..."], bars 0 3 8 (sing Flute 1 0.7)]
    , [hold Strings 0 0.6, ripple Harp 0 0.6 ["024.42", "0.2.3."], sing Flute 1 0.7, ground Viol (-1) 0.9 0.4, answer Harp 1 0.4] ]
  Abroad Vale Day ->
    [ [ripple Lute 0 0.7 ["0.2.3.", "012321"], ground Pizzicato (-1) 0.5 0.7, sing Flute 1 0.8, bars 4 7 8 (hold Strings 0 0.5)]
    , [ripple Lute 0 0.7 ["012321", "023432"], ground Viol (-1) 0.9 0.5, sing Fiddle 0 0.9, within (>= 8) (shadow Reed 0 0.45), hold Strings 0 0.5, answer Harp 1 0.5] ]
  Abroad Vale Dusk ->
    [ [ripple Lute 0 0.6 ["0.2.3.", "0..2.."], ground Viol (-1) 0.9 0.5, sing Reed 0 0.8]
    , [ripple Harp 0 0.6 ["0.2.3."], hold Strings (-3) 0.6, sing Viol (-1) 0.9, bars 4 7 8 (shadow Reed 0 0.4), answer Harp 1 0.4] ]
  Abroad Vale Night ->
    [ [hold Strings (-5) 0.6, bars 0 3 8 (sing Chimes 1 0.5), bars 4 7 8 (ripple Harp 0 0.45 ["0...2."])]
    , [hold Strings (-5) 0.6, drone Choir (-1) 0.35, bars 0 3 8 (sing Flute 0 0.7), bars 4 7 8 (sing Chimes 1 0.4)] ]

  Abroad Woods Dawn ->
    [ [hold Strings 0 0.45, ripple Harp 0 0.5 ["0.2.3.", "...2.."], bars 0 3 8 (sing Flute 1 0.7)]
    , [hold Strings 0 0.5, ripple Harp 0 0.6 ["012321"], bars 0 5 8 (sing Flute 1 0.7), answer Chimes 1 0.35] ]
  Abroad Woods Day ->
    [ [ripple Harp 0 0.7 ["012321", "023432"], ground Pizzicato (-1) 0.5 0.7, sing Reed 0 0.9, answer Flute 1 0.4]
    , [ripple Harp 0 0.7 ["012343", "023432"], ground Viol (-1) 0.9 0.5, sing Flute 1 0.75, within (>= 16) (shadow Reed 0 0.6), bars 4 7 8 (hold Strings 0 0.5), beat 0.35 ["t..t.t", "t....."]] ]
  Abroad Woods Dusk ->
    [ [ripple Harp (-1) 0.6 ["0.2.3.", "0.2..."], hold Strings (-3) 0.4, sing Reed (-1) 0.9]
    , [ripple Harp (-1) 0.6 ["012321"], hold Strings (-3) 0.6, sing Viol (-1) 0.9, answer Chimes 1 0.35] ]
  Abroad Woods Night ->
    [ [drone Choir (-1) 0.45, bars 0 3 8 (sing Chimes 0 0.6), bars 6 6 8 (ripple Pizzicato (-1) 0.5 ["0.1.2."])]
    , [hold Choir (-4) 0.55, bars 0 3 8 (sing Reed (-1) 0.7), answer Chimes 1 0.45, bars 4 4 8 (ripple Harp 0 0.4 ["0123.."])] ]

  Abroad Heath Dawn ->
    [ [drone Pipes (-1) 0.4, bars 0 3 8 (sing Flute 1 0.7)]
    , [drone Pipes (-1) 0.4, hold Strings 0 0.5, sing Flute 1 0.7, ripple Harp 0 0.4 ["0.2.....", "....3.2."]] ]
  Abroad Heath Day ->
    [ [drone Pipes (-1) 0.55, sing Fiddle 1 0.8, ripple Lute 0 0.5 ["0.2.3.2.", "0...2..."]]
    , [drone Pipes (-1) 0.5, sing Fiddle 1 0.8, shadow Viol 0 0.6, hold Strings 0 0.5, ripple Lute 0 0.6 ["02321232"], beat 0.4 ["D.......", "D.....t."]] ]
  Abroad Heath Dusk ->
    [ [drone Pipes (-1) 0.4, sing Viol 0 0.9, bars 3 3 4 (ripple Harp 0 0.5 ["0.1.2.3."])]
    , [drone Pipes (-1) 0.4, hold Strings (-3) 0.6, sing Viol 0 0.9, bars 4 7 8 (shadow Reed 0 0.5)] ]
  Abroad Heath Night ->
    [ [drone Strings (-1) 0.6, bars 0 3 8 (sing Flute 0 0.8)]
    , [drone Strings (-1) 0.6, hold Choir (-2) 0.35, bars 4 7 8 (sing Flute 1 0.6), bars 0 1 8 (ripple Chimes 0 0.3 ["0...2...", "3......."])] ]

  Abroad Fen Dawn ->
    [ [drone Strings (-1) 0.5, bars 0 3 7 (sing Reed 0 0.7), ripple Chimes 1 0.25 ["..0.......", ".......2.."]]
    , [hold Strings (-3) 0.6, sing Reed 0 0.7, ripple Chimes 1 0.3 ["..0....2..", ".....1...."]] ]
  Abroad Fen Day ->
    [ [hold Strings (-3) 0.6, sing Viol 0 0.9, ripple Pizzicato (-1) 0.5 ["0..2......", "0....1...."]]
    , [hold Strings (-3) 0.6, sing Viol 0 0.9, bars 3 6 7 (shadow Reed 0 0.6), ripple Harp 0 0.45 ["0.1.2.1.0.", "0.2.3....."], ground Viol (-2) 0.9 0.5, answer Chimes 1 0.3] ]
  Abroad Fen Dusk ->
    [ [drone Pipes (-1) 0.35, sing Reed (-1) 0.9, ripple Chimes 1 0.25 ["....0.....", ".........1"]]
    , [hold Choir (-3) 0.5, sing Viol (-1) 1, ripple Harp 0 0.35 ["0...2.....", "0..1..2..."]] ]
  Abroad Fen Night ->
    [ [drone Choir (-1) 0.5, bars 0 2 7 (sing Chimes 0 0.6), ripple Chimes 1 0.2 ["......2...", "..0......."]]
    , [hold Choir (-4) 0.6, bars 3 6 7 (sing Viol (-1) 0.8), bars 0 2 7 (sing Chimes 0 0.5), ground Viol (-2) 0.9 0.4] ]

  Abroad Highland Dawn ->
    [ [hold Strings 0 0.6, bars 0 3 9 (sing Horn 0 0.6), ripple Harp 1 0.35 ["0...2...", "3......."]]
    , [hold Strings 0 0.7, bars 0 7 9 (sing Flute 1 0.7), answer Horn 0 0.4, ripple Harp 1 0.4 ["0.2.3.2."]] ]
  Abroad Highland Day ->
    [ [hold Strings 0 0.7, sing Horn 0 0.8, ground Viol (-1) 0.95 0.5, ripple Harp 1 0.4 ["0.2.3.2.", "0.1.2..."]]
    , [hold Strings 3 0.7, sing Horn 0 0.85, sing Fiddle 1 0.45, shadow Viol 0 0.5, ground Viol (-1) 0.95 0.6, ripple Harp 1 0.45 ["01232123"], beat 0.5 ["D.......", "......D."]] ]
  Abroad Highland Dusk ->
    [ [hold Strings (-3) 0.7, sing Viol 0 0.9, bars 3 3 4 (answer Horn 0 0.5)]
    , [hold Strings (-3) 0.7, hold Choir 0 0.4, sing Horn 0 0.7, ripple Harp 0 0.4 ["0...2...", "0..2...."]] ]
  Abroad Highland Night ->
    [ [hold Choir (-2) 0.5, bars 0 3 9 (sing Chimes 1 0.5)]
    , [hold Strings (-5) 0.6, hold Choir (-2) 0.4, bars 0 3 9 (sing Horn (-1) 0.6), answer Chimes 1 0.35] ]

  -- Something of a requiem, for one who will not lie down.
  Below Veldrane ->
    [ [drone Organ (-1) 0.4, sing Choir 0 0.8, bars 0 0 4 (beat 0.5 ["D......."])]
    , [hold Organ (-3) 0.45, sing Choir 0 0.8, sing Viol (-1) 0.6, shadow Choir 0 0.5, answer Chimes 1 0.35, beat 0.5 ["D.......", "........"]] ]
  -- The dead dance, and rattle as they go.
  Below Ossuary ->
    [ [drone Choir (-2) 0.3, sing Bones 0 0.8, beat 0.35 ["k.......", "....k.k."]]
    , [hold Choir (-7) 0.55, sing Bones 0 0.8, shadow Bones 0 0.5, ripple Pizzicato (-1) 0.6 ["0...2...", "0...2.1."], bars 3 3 4 (beat 0.4 ["k.kkk.k."])] ]
  -- Seven to the bar, like something with too many legs.
  Below Rootbound ->
    [ [ripple Pizzicato (-1) 0.7 ["0.1.2..", "0.1.2.1"], bars 0 7 16 (sing Reed 0 0.7), bars 3 3 4 (beat 0.3 ["....kkk"])]
    , [ripple Pizzicato (-1) 0.7 ["0.1.2..", "0121232"], sing Viol 0 0.8, drone Strings (-1) 0.5, bars 7 7 8 (beat 0.4 ["k.k.kkk"])] ]
  -- Horns for old kings.
  Below Barrow ->
    [ [drone Pipes (-1) 0.5, sing Horn 0 0.7, beat 0.6 ["D.......", "D.....D."]]
    , [drone Pipes (-1) 0.5, hold Choir (-2) 0.5, sing Horn 0 0.7, shadow Horn 0 0.5, beat 0.6 ["D.......", "D...D.D."]] ]
  Below Drowned ->
    [ [ripple Harp 0 0.45 ["0123..", "...321"], bars 0 7 8 (sing Chimes 0 0.6)]
    , [hold Choir (-3) 0.45, ripple Harp 0 0.45 ["012343", "432123"], sing Chimes 1 0.45, ground Viol (-1) 0.9 0.4] ]
  Below Mine ->
    [ [drone Strings (-2) 0.55, sing Crystal 1 0.6, bars 3 3 4 (beat 0.5 ["a..a......"])]
    , [hold Strings (-5) 0.6, sing Crystal 1 0.6, sing Viol (-1) 0.5, ripple Pizzicato (-1) 0.6 ["0..2......", "0.....2..."], beat 0.35 ["a.........", "....a....."]] ]

  AtInn _ False ->
    [ [sing Lute 0 0.8, bars 0 0 2 (ground Lute (-1) 0.9 0.6)]
    , [sing Lute 0 0.8, ground Lute (-1) 0.9 0.6, answer Lute 0 0.4, within (>= 8) (shadow Lute 0 0.45)] ]
  AtInn _ True ->
    [ [sing Fiddle 0 0.8, strum, beat 0.6 [feet]]
    , [sing Whistle 1 0.7, strum, ground Pizzicato (-1) 0.4 0.8, beat 0.6 [feet, feet ++ "t"]]
    , [sing Fiddle 0 0.8, sing Whistle 1 0.6, shadow Reed 0 0.45, strum, ground Pizzicato (-1) 0.4 0.8, beat 0.75 [feet]] ]
    where
      metre = aiMetre (airFor p)
      strum = stab Lute 0 0.45 [case metre of 3 -> ".xx"; 6 -> "..x..x"; 8 -> "..x...x."; _ -> ".x.x"]
      feet = case metre of 3 -> "S.t"; 6 -> "S.tS.t"; 8 -> "S.t.S.tt"; _ -> "StSt"

-- | What goes over a piece in a fight. It can stand alone as well, as the
-- piece may be having a rest. Nobody fights in a tavern.
battle :: Piece -> [Part]
battle p = case p of
  Abroad Vale _ ->
    [ beat 0.9 ["D..t.tD.t.t.", "D..t.tD.t.t.", "D..t.tD.t.t.", "D.tt.tDtDttt"], drive Cellos (-2) 0.9 ["0.00.04.00.2"]
    , bars 4 7 8 (stab Horn (-3) 0.63 ["x.....x....."]), bars 0 3 8 (stab Horn (-3) 0.56 ["x..........."]) ]
  Abroad Woods _ ->
    [ beat 0.9 ["D..t.tD.kt.k", "D..t.tD.ktkk"], drive Cellos (-2) 0.9 ["0.00.04.40.2", "0.00.07.42.1"], bars 6 7 8 (stab Horn (-3) 0.63 ["x..x.."]), bars 0 3 8 (stab Horn (-3) 0.49 ["x....."]) ]
  Abroad Heath _ ->
    [ beat 0.9 ["D..tD.t.D..tD.tt", "D..tD.t.D.ttDtDt"], drive Cellos (-1) 0.9 ["0.0004.00.0002.1"], drone Pipes (-1) 0.5, bars 2 3 4 (stab Horn 0 0.56 ["x.....x."]) ]
  Abroad Fen _ ->
    [ beat 0.9 ["D...t.D.t...D.t.D.t.", "D...t.D.t.t.D.t.DtDt"], drive Cellos (-2) 0.95 ["0.0.1.0.4.0.0.1.0.2."], bars 5 6 7 (stab Choir (-3) 0.98 ["x....x...."]), bars 0 2 7 (stab Horn (-3) 0.49 ["x........."]) ]
  Abroad Highland _ ->
    [ beat 0.95 ["D..DD.t.D..DD.t.", "D..DD.t.D.tDDttt"], drive Cellos (-1) 0.9 ["0.0004.00.0402.1"], stab Horn (-3) 0.63 ["x.......", "x.....x."] ]
  Below Veldrane ->
    [ beat 1 ["D..tD.t.D..tD.t.", "D..tD.t.D.ttDDtt"], drive Cellos (-1) 0.95 ["0.0004.00.0002.1", "0.0004.07.0402.1"], stab Organ (-3) 0.7 ["x.......", "x.....x."], bars 4 7 8 (stab Choir 0 0.98 ["x...x..."]) ]
  Below Ossuary ->
    [ beat 0.9 ["D.kkD.k.D.kkD.kk", "D.kkD.k.DkkkDkDk"], drive Cellos (-2) 0.9 ["0.0001.00.0004.2"], drive Bones (-1) 0.5 ["0...4...7...4.2."], bars 4 7 8 (stab Horn (-7) 0.63 ["x.....x."]) ]
  Below Rootbound ->
    [ beat 0.9 ["D.t.D.t", "D.tkD.t", "D.t.D.t", "DkttDkt"], drive Cellos (-1) 0.95 ["0.0.040", "0.0.021"], bars 4 7 8 (stab Horn (-3) 0.63 ["x...x.."]), bars 0 3 8 (drive Pizzicato 0 0.5 ["..7.4.2"]) ]
  Below Barrow ->
    [ beat 1 ["D..DD..DD..DD.t.", "D..DD..DD.DDDtDt"], drive Cellos (-1) 0.95 ["0.0.0.000.0.4.2."], stab Horn (-3) 0.7 ["x.......", "x...x..."] ]
  Below Drowned ->
    [ beat 0.9 ["D.t.D.t.D.tt", "D.t.D.t.DtDt"], drive Cellos (-2) 0.95 ["0.0.4.0.0.2."], bars 4 7 8 (stab Choir (-3) 0.98 ["x..x.."]), bars 0 3 8 (stab Horn (-3) 0.49 ["x....."]) ]
  Below Mine ->
    [ beat 0.9 ["D.t.Dta.t.", "D.t.DtatDt"], drive Cellos (-2) 0.95 ["0.0010.040", "0.0010.021"], bars 2 3 4 (stab Horn (-7) 0.63 ["x.....x..."]) ]
  AtInn _ _ -> []
