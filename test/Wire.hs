-- | Two linked copies of a game with a pretend line between them, which is as
-- bad as one likes: late, uneven, and losing, doubling and muddling packets. It
-- all goes the same way each time, so that whatever goes wrong can be looked into.
module Wire (Line (..), perfect, Side (..), Two (..), converse) where

import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM

import Daggerhask.Game
import Daggerhask.Message
import Daggerhask.Noise (hash)
import Daggerhask.Rollback

data Line = Line
  { lnLag, lnJitter :: !Float        -- ^ how late packets are at least, and by how much more at most, in milliseconds one way
  , lnLoss, lnDoubled :: !Float      -- ^ how many of all packets
  , lnCut :: !(Int, Int)             -- ^ nothing gets through between these times, in sixtieths of a second
  , lnSeed :: !Int }

perfect :: Line
perfect = Line 0 0 0 0 (0, 0) 1

-- | One end of the line.
data Side s = Side
  { sdPeer :: !Peer
  , sdMind :: s                      -- ^ whatever decides what this player does
  , sdDid :: !(IM.IntMap Input)      -- ^ what they did in each step
  , sdWaits :: !Int }                -- ^ times that a step was due but was not played

data Two s = Two { tkTime :: !Int, tkSides :: (Side s, Side s), tkSent :: !Int, tkMail :: [(Int, Int, B.ByteString)] }

-- | Play on from a game that both have, a sixtieth of a second at a time. Each
-- side goes by its own clock, which tells whether it moves at some time. What
-- a player does may depend on who they are, the step and the game as they see it.
converse :: Line -> (Int -> Int -> Bool) -> (Int -> Int -> s -> World -> Game -> (s, Input)) -> (Int -> s) -> (Int, Int) -> World -> Game -> [Two s]
converse line ticks act mind (a, b) w g = iterate onward (Two 0 (side a, side b) 0 [])
  where
    side k = Side (linked k w g) (mind k) IM.empty 0
    onward (Two t (x, y) n mail) = Two (t + 1) (x', y') (n + length out) (concat (zipWith (delivered t) [n ..] out) ++ filter (\(at, _, _) -> at > t) mail)
      where
        (x', toB) = turn a b x
        (y', toA) = turn b a y
        out = toB ++ toA
        turn me friend s
          | ticks me t = (done, [(friend, pack (News 0 1 (packet (sdPeer done))))])
          | otherwise = (s, [])
          where
            peer = receive [ read' p | (at, to, p) <- mail, to == me, at <= t ] (sdPeer s)
            (mind', inp) = uncurry (act me (played peer) (sdMind s)) (present peer)
            done = case play inp peer of
              (True, p) -> s { sdPeer = p, sdMind = mind', sdDid = IM.insert (played peer) inp (sdDid s) }
              (False, p) -> s { sdPeer = p, sdWaits = sdWaits s + 1 }
    read' bytes = case unpack bytes of Just (News _ _ p) -> p; _ -> error "wire: a packet that cannot be read"
    -- What arrives while a side's clock stands still is there when it next looks.
    delivered t i (to, p)
      | luck 0 < lnLoss line || t >= fst (lnCut line) && t < snd (lnCut line) = []
      | otherwise = [ (arrival j, to, p) | j <- 0 : [ 1 | luck 2 < lnDoubled line ] ]
      where
        luck = hash (lnSeed line) i
        arrival j = t + 1 + floor ((lnLag line + lnJitter line * luck (3 + j)) * 0.06)
