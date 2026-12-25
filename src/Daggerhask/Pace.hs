-- | Keeping time. The rules always move on by the same sixtieth of a second,
-- however fast the screen is, so that two linked games can take the very same
-- steps. This shares out what the player does among those steps, and works out
-- what to draw in between.
module Daggerhask.Pace (stepTime, Pace, begin, pace, Turning, held, glimpse) where

import Control.Applicative ((<|>))
import qualified Data.Map.Strict as M

import Daggerhask.Game

-- | Seconds in a step.
stepTime :: Float
stepTime = 1 / 60

-- | How fast keys are turning the view, along and up, in radians a second.
type Turning = (Float, Float)

data Pace = Pace
  { paOwed :: !Double        -- ^ time that no step has covered yet, always less than one
  , paWaiting :: !Input      -- ^ what the player has done since the last step
  , paTurning :: !Turning }
  deriving (Eq, Show)

begin :: Pace
begin = Pace 0 noInput (0, 0)

-- | Take in a frame: how long it was, how keys are turning the view, and what
-- else the player did. Gives the input for each step that is now due. If the
-- computer cannot keep up the game slows down, rather than fall behind for good.
pace :: Double -> Turning -> Input -> Pace -> ([Input], Pace)
pace dt turning new (Pace owed waiting _) = (take due (map turned (doing : repeat (held doing))), Pace left (if due > 0 then held doing else doing) turning)
  where
    doing = waiting `also` new
    total = owed + max 0 dt
    size = 1 / 60 :: Double
    (due, left) | total >= 4 * size = (3, 0)
                | otherwise = let n = floor (total / size) in (n, max 0 (total - fromIntegral n * size))
    turned i = i { inTurn = inTurn i + fst turning * stepTime, inLook = inLook i + snd turning * stepTime }

-- | What someone did, and then did besides, before there was a step to do it in.
-- Nothing pressed is lost, and of two choices the first counts.
also :: Input -> Input -> Input
also a b = b
  { inTurn = inTurn a + inTurn b, inLook = inLook a + inLook b
  , inJump = either' inJump, inUse = either' inUse, inCast = either' inCast, inDrink = either' inDrink, inSpell = either' inSpell, inBlink = either' inBlink
  , inSwing = inSwing a <|> inSwing b, inAimed = if inSwing a /= Nothing then inAimed a else inAimed b
  , inSheet = either' inSheet, inInventory = either' inInventory, inMap = either' inMap, inBack = either' inBack
  , inChoice = inChoice a <|> inChoice b, inTravel = either' inTravel, inPick = inPick a <|> inPick b }
  where either' f = f a || f b

-- | What goes on after a step, until something else is known: keys held down,
-- but none of those just pressed.
held :: Input -> Input
held i = noInput { inForward = inForward i, inStrafe = inStrafe i, inRun = inRun i, inBlinkHeld = inBlinkHeld i, inGuard = inGuard i }

-- | The game to draw, between the last step and the one before it. The view
-- turns at once, since waiting for a step would make the mouse feel heavy.
glimpse :: Pace -> Game -> Game -> Game
glimpse (Pace owed waiting (along, up)) old new = new { gPlayer = me, gMobs = M.adjust (map drift) (gArea new) (gMobs new), gShots = map back (gShots new) }
  where
    part = realToFrac owed / stepTime
    p = gPlayer old; q = gPlayer new
    mix a b = a + (b - a) * part
    same = gArea old == gArea new
    -- Anyone who went further than legs take them in a step did not walk.
    near (x, y, z) (x', y', z') = abs (x - x') + abs (y - y') + abs (z - z') < 1
    me = looking (if same && near (playerAt p) (playerAt q) then q { plX = mix (plX p) (plX q), plY = mix (plY p) (plY q), plZ = mix (plZ p) (plZ q), plBob = mix (plBob p) (plBob q) } else q)
    looking v | gScreen new /= Playing = v
              | otherwise = v { plYaw = plYaw v + inTurn waiting + along * realToFrac owed, plPitch = max (-1.2) (min 1.2 (plPitch v + inLook waiting + up * realToFrac owed)) }
    before = M.fromList [ (mbId m, m) | same, m <- M.findWithDefault [] (gArea old) (gMobs old) ]
    drift m = case M.lookup (mbId m) before of
      Just o | near (mobAt o) (mobAt m) -> m { mbX = mix (mbX o) (mbX m), mbY = mix (mbY o) (mbY m), mbZ = mix (mbZ o) (mbZ m) }
      _ -> m
    back s = let t = (1 - part) * stepTime in s { shX = shX s - shDX s * t, shY = shY s - shDY s * t, shZ = shZ s - shDZ s * t }
