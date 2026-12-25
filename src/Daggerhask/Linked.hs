-- | Playing with a friend, frame by frame: what is played, seen and heard. The
-- other half, "Daggerhask.Line", carries the packets.
module Daggerhask.Linked (Linked, peer, meet, linkUp, setOut, frame, now, news, stuck, apart, view, alone, slipping) where

import qualified Data.Map.Strict as M

import Daggerhask.Cues (cuesBetween)
import Daggerhask.Game
import Daggerhask.Pace
import Daggerhask.Rollback
import Daggerhask.Sound (Cue)

data Linked = Linked
  { peer :: !Peer
  -- | How far from their places others are still drawn, after those were put
  -- right, so that they glide there instead of jumping.
  , lkSlips :: !(M.Map Who (Float, Float, Float))
  , lkOff :: !Bool  -- ^ whether the last step that was due has been put off
  }

data Who = Fellow !Int | Beast !Int deriving (Eq, Ord)

-- | Start as one of two players, 0 or 1, in a new game with some seed.
meet :: Int -> Int -> Linked
meet self seed = linkUp self w (setOut w seed) where w = buildWorld seed

-- | Start from some game that both have.
linkUp :: Int -> World -> Game -> Linked
linkUp self w g = Linked (linked self w g) M.empty False

-- | Two people side by side at the start of a new game.
setOut :: World -> Int -> Game
setOut w seed = seenBy 0 (greeted (beside (seenBy 1 (greeted (join 1 (gPlayer g) g)))))
  where
    g = (newGame w seed) { gScreen = Playing }
    greeted h = h { gLog = [(5, "Seek out Elder Maerwyn at the crossroads.")] }
    beside h = h { gPlayer = (gPlayer h) { plX = plX (gPlayer h) + 1.2 } }

now :: Linked -> (World, Game)
now = present . peer

-- | What to send to the friend, after every frame with a step in it.
news :: Linked -> Packet
news = packet . peer

-- | Has the friend not been heard of for so long that the game stands still?
stuck :: Linked -> Bool
stuck = overdue . peer

-- | Have the two games turned out to be different? See 'partedAt'.
apart :: Linked -> Bool
apart l = partedAt (peer l) /= Nothing

-- | Take in what came from the friend, and play the steps that are due. Gives
-- what is heard, and any input that it was too early to play.
frame :: Double -> [Packet] -> [Input] -> Linked -> ([Cue], [Input], Linked)
frame dt ps due l0 = (righted ++ cues, waiting, Linked p2 slips (if null due then lkOff l0 else off))
  where
    (w0, g0) = now l0
    p1 = receive ps (peer l0)
    (w1, g1) = present p1
    changed = replayed p1 /= replayed (peer l0)
    -- Going back can bring news of its own, such as a friend who began to swing
    -- a moment ago.
    righted = if changed then cuesBetween w1 g0 g1 else []
    slips = M.filter (\(x, y, z) -> abs x + abs y + abs z > 0.005) (M.map fading (if changed then M.unionWith plus moved (lkSlips l0) else lkSlips l0))
    moved = if wSpec w0 == wSpec w1 && gArea g0 == gArea g1 then M.mapMaybe id (M.intersectionWith from (places g0) (places g1)) else M.empty
    from (x, y, z) (x', y', z') = let d = (x - x', y - y', z - z') in if size d > 0 && size d < slipping then Just d else Nothing
    fading (x, y, z) = let k = realToFrac (exp (-12 * max 0 dt)) in if size (x, y, z) > slipping then (0, 0, 0) else (x * k, y * k, z * k)
    plus (a, b, c) (x, y, z) = (a + x, b + y, c + z)
    size (x, y, z) = sqrt (x * x + y * y + z * z)
    (cues, waiting, off, p2) = go due p1
    go [] p = ([], [], False, p)
    go (i : is) p = case play i p of
      -- What is pressed while nothing moves should not all happen at once later.
      (False, p') -> ([], if overdue p then [] else i : is, True, p')
      (True, p') -> let (w, g) = present p; (_, h) = present p'; (cs, rest, o, q) = go is p' in (cuesBetween w g h ++ cs, rest, o, q)

-- | Further than this, in metres, nobody was put right by a little: they
-- blinked, or came through a door.
slipping :: Float
slipping = 2

places :: Game -> M.Map Who (Float, Float, Float)
places g = M.fromList ([ (Fellow k, playerAt (gPlayer h)) | k <- party g, k /= gSelf g, let h = seenBy k g, gArea h == gArea g ]
  ++ [ (Beast (mbId m), mobAt m) | m <- M.findWithDefault [] (gArea g) (gMobs g) ])

-- | The game to draw; see 'glimpse'.
view :: Pace -> Linked -> Game
view p l = g { gMobs = M.adjust (map creature') (gArea g) (gMobs g), gFellows = M.mapWithKey fellow (gFellows g) }
  where
    g = if stuck l then snd (now l) else glimpse (lkOff l) p (earlier (peer l)) (snd (now l))
    slip = flip M.lookup (lkSlips l)
    creature' m = case slip (Beast (mbId m)) of Just (x, y, z) -> m { mbX = mbX m + x, mbY = mbY m + y, mbZ = mbZ m + z }; _ -> m
    fellow k m = case slip (Fellow k) of Just (x, y, z) -> let q = mePlayer m in m { mePlayer = q { plX = plX q + x, plY = plY q + y, plZ = plZ q + z } }; _ -> m

-- | The game as it is for whoever is left when the other has gone.
alone :: Linked -> (World, Game)
alone l = (w, g { gFellows = M.empty, gWish = Nothing, gHelping = Nothing }) where (w, g) = now l
