-- | What players do for each other: agree on what takes everyone's time, and
-- help each other up.
module Daggerhask.Game.Together (agreed, propose, settled, helpReach, helpTime, fallenHere, kneel, helpUp, risen) where

import qualified Data.Map.Strict as M

import Daggerhask.Game.Space
import Daggerhask.Game.State

-- | Has everyone else asked for this too, and are they still in a state to do
-- it? Those who have fallen are not waited for, and someone alone need ask nobody.
agreed :: Wish -> (Game -> Bool) -> Game -> Bool
agreed wish fit g = and [ gWish h == Just wish && fit h | k <- living g, k /= gSelf g, let h = seenBy k g ]

-- | Ask the others for something. It stands until the player goes elsewhere or
-- asks for something else.
propose :: String -> Wish -> Game -> Game
propose what wish g = seenBy (gSelf g) (foldr (\k -> say ("One of your party wants to " ++ what ++ ".") . seenBy k) asked others)
  where
    asked = say ("You will " ++ what ++ " once everyone wants to.") g { gWish = Just wish }
    others = [ k | k <- living g, k /= gSelf g ]

-- | Forget what anyone asked for, once it happens.
settled :: Game -> Game
settled g = g { gWish = Nothing, gFellows = M.map (\m -> m { meWish = Nothing }) (gFellows g) }

-- | How near someone must be to help another up, in metres.
helpReach :: Float
helpReach = 2.2

-- | Seconds that it takes.
helpTime :: Float
helpTime = 3

-- | Others who have fallen near enough to be helped, whatever way they lie.
fallenHere :: Game -> [Int]
fallenHere g = [ k | k <- downed g, k /= gSelf g, let h = seenBy k g, gArea h == gArea g, distTo (gPlayer g) (playerAt (gPlayer h)) < helpReach ]

-- | Start to help someone up.
kneel :: Int -> Game -> Game
kneel k g
  | fmap fst (gHelping g) == Just k = g  -- pressing again does not begin again
  | otherwise = seenBy (gSelf g) (say "Somebody kneels beside you." (seenBy k (say "Hold still, and help them up." g { gHelping = Just (k, 0) })))

-- | Go on helping, for as long as the player does nothing else. A blow breaks
-- it off as well; see 'harm'.
helpUp :: World -> Float -> Input -> Game -> Game
helpUp world dt inp g = case gHelping g of
  Nothing -> g
  Just (k, t)
    | k `notElem` fallenHere g || busy || not (sightline world g (headAt (playerAt (gPlayer g))) (headAt (playerAt (playerOf k g)))) -> g { gHelping = Nothing }
    | t + dt < helpTime -> g { gHelping = Just (k, t + dt) }
    | otherwise -> seenBy (gSelf g) (say "You are back on your feet." (onPlayer (\p -> p { plHealth = plMaxHealth p / 3 }) (risen (seenBy k (say "They are back on their feet." g { gHelping = Nothing })))))
  where busy = abs (inForward inp) + abs (inStrafe inp) > 0.01 || inJump inp || inBlink inp || inBlinkHeld inp || inCast inp || inGuard inp || gSwing g /= Nothing

-- | Up again, with nothing left of what the player was doing when they fell.
-- How well they are is for others to say.
risen :: Game -> Game
risen g = onPlayer (\p -> p { plHealing = 0, plVelY = 0 })
  g { gScreen = Playing, gSwing = Nothing, gFlow = noFlow, gGuard = Guard Nothing 0 0, gCast = Nothing, gHurt = 0, gBlink = 0, gPoise = 0, gHelping = Nothing, gWish = Nothing }
