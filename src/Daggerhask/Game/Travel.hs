-- | Journeys across the province by the travel map.
module Daggerhask.Game.Travel
  ( Dest (..), destinations, unfold, towards, journey, afterDark, setOut
  ) where

import Prelude hiding (atan2)
import Data.List (minimumBy)
import Data.Ord (comparing)

import Daggerhask.Dungeon (Goal (..))
import Daggerhask.Game.Combat
import Daggerhask.Game.Magic
import Daggerhask.Game.Monsters
import Daggerhask.Game.Setting
import Daggerhask.Game.State
import Daggerhask.Game.Together
import Daggerhask.Overworld (arrival)
import Daggerhask.Province
import Daggerhask.Sprites (Look (..))
import Daggerhask.Trig (atan2)
import Daggerhask.World

-- | Somewhere on the travel map, and where a traveller arrives.
data Dest = Dest { dsName, dsKind :: String, dsX, dsZ :: !Float, dsArrive :: !(Float, Float, Float) }

-- | Every settlement by its index, then the crypt the player has business in.
destinations :: Game -> [Dest]
destinations g = [ Dest (tnName t) (kindName (tnKind t)) (tnX t) (tnZ t) (arrival t) | t <- towns ]
  ++ [ Dest (stName s) "crypt" (stX s) (stZ s) (stX s, stZ s - 7, 0) | errand, let s = siteAt (openSite g) ]
  where errand = maybe (gQuest g == Seeking) (\j -> jbState j == Underway && jbSite j >= 0) (gJob g)

-- | Open the travel map at the place the player most likely wants.
unfold :: Game -> Game
unfold g
  | gArea g /= Wilds = say "You must be outdoors to set out." g { gScreen = Playing }
  | otherwise = g { gScreen = Travel wanted }
  where
    wanted | length (destinations g) > length towns = length towns
           | otherwise = case gJob g of
               Just j | jbState j == Underway, Deliver i <- jbGoal j -> i
                      | jbState j == Fulfilled -> jbHome j
               _ -> tnId (here g)

-- | The next place in some direction on the map.
towards :: (Float, Float) -> Int -> Game -> Int
towards (ux, uz) i g = case [ (d * (1.6 - along / d), k) | (k, q) <- zip [0 ..] ds, k /= i, let dx = dsX q - dsX from; dz = dsZ q - dsZ from; d = max 1 (sqrt (dx * dx + dz * dz)); along = dx * ux + dz * uz, along > 0.5 * d ] of
  [] -> i
  xs -> snd (minimum xs)
  where
    ds = destinations g
    from = ds !! max 0 (min (length ds - 1) i)

-- | Metres to a place, and minutes to walk there. Roads wind a little.
journey :: Game -> Dest -> (Float, Float)
journey g q = (d, d * 1.25 / 3.2 * 0.2) where p = gPlayer g; d = distTo p (dsX q, plY p, dsZ q)

-- | How far along a journey each stretch of darkness falls, from 0 to 1.
afterDark :: Game -> Dest -> [Float]
afterDark g q = [ f | k <- [1 .. 19 :: Int], let f = fromIntegral k / 20, nightAt (gClock g + realToFrac (f * snd (journey g q))) ]

-- | Walk to a place, unless wolves have other ideas. A party goes together,
-- and so has to be together.
setOut :: World -> Dest -> Game -> Game
setOut world q g
  | or [ inDanger world (seenBy k g) | k <- living g ] = say "You cannot set out with enemies about." g
  | d < 120 = say "You are already there." g
  | not (all (beside . (`seenBy` g)) (living g)) = say "The others are too far off to set out with you." g
  | not (agreed wish beside g) = propose ("set out for " ++ lowerThe (dsName q)) wish g
  | d > 500, r1 < 0.35, f : _ <- drop (floor (r2 * fromIntegral (length dark))) dark, spot : _ <- stretches f =
      let g' = goTo spot (gClock g + realToFrac (f * minutes)) g3
      in sayHere "Wolves have your scent!" (setMobs (mobsHere g' ++ take 3 (lairsBehind world r3 g')) g')
  | otherwise = sayHere ("You reach " ++ lowerThe (dsName q) ++ " after " ++ hours ++ ".") (goTo (dsArrive q) (gClock g + realToFrac minutes) g3)
  where
    (d, minutes) = journey g q
    wish = JourneyTo (dsName q)
    beside h = gArea h == Wilds && distTo p (playerAt (gPlayer h)) < 30
    dark = afterDark g q
    (r1, g1) = roll g; (r2, g2) = roll g1; (r3, g3) = roll g2
    hours = case round (minutes / 60) :: Int of 0 -> "a short walk"; 1 -> "an hour"; n -> show n ++ " hours"
    p = gPlayer g
    -- The nearest open road to the point the journey has got to.
    stretches f =
      let x = plX p + (dsX q - plX p) * f; z = plZ p + (dsZ q - plZ p) * f
          gap (a, b) = (a - x) * (a - x) + (b - z) * (b - z)
      in case [ c | r <- roads, c@(a, b) <- rdPath r, not (nearVillage a b) ] of
           [] -> []
           cs -> let (a, b) = minimumBy (comparing gap) cs in [(a, b, atan2 (dsX q - a) (dsZ q - b))]
    goTo (x, z, yaw) t h = asEach (living h) (\k -> onPlayer (\v -> v { plX = x, plZ = z, plY = groundOf (wWilds world) x z, plYaw = yaw, plPitch = 0, plVelY = 0, plFatigue = plMaxFatigue v, plMagicka = magickaCap v }) k { gSwing = Nothing, gCast = Nothing })
      (settled (setMobs [ m | m <- mobsHere h, mbLook m /= LWolf ] h)) { gClock = t, gShots = [ s | s <- gShots h, shArea s /= Wilds ] }
