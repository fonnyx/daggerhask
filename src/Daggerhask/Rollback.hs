-- | Two copies of a game, each on its own machine, kept the same by sending
-- each other nothing but what the players do. Neither is in charge.
--
-- Nobody waits for the other's input to arrive. Each copy guesses that a friend
-- goes on holding the same keys, and plays on. When it learns better, it goes
-- back to the first step it guessed wrong, and plays from there again with what
-- really happened. So whoever plays never feels the lag in what they do
-- themselves, only that the friend is now and then put right.
--
-- This needs the rules to give the very same answers to both; see 'stepAll' and
-- "Daggerhask.Trig". Everything here is pure, and carrying the packets is up
-- to others. They may be lost, late, doubled or out of order.
module Daggerhask.Rollback
  ( Peer, Packet (..), linked, present, play, packet, receive
  , overdue, earlier, played, settled, replayed, partedAt, window, checkEvery, checksum
  ) where

import Data.Bits (xor)
import Data.Char (ord)
import qualified Data.IntMap.Strict as IM
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Word (Word64)

import Daggerhask.Game
import Daggerhask.Pace (held, stepTime)

-- | A game before some step, with the world it needs.
data Moment = Moment !World !Game

-- | One of the two copies. Steps are counted from 0.
data Peer = Peer
  { prSelf, prFriend :: !Int          -- ^ which player each is
  , prNow :: !Int                     -- ^ steps played, and so also the next one
  , prMoments :: !(IM.IntMap Moment)  -- ^ before each step from the last settled one up to the next
  , prMine :: !(IM.IntMap Input)      -- ^ own input, as far back as anyone may still need it
  , prTheirs :: !(IM.IntMap Input)    -- ^ the friend's, as it arrived, from the last settled step on
  , prGuesses :: !(IM.IntMap Input)   -- ^ what was taken for the friend's while it was not known
  , prKnown :: !Int                   -- ^ the friend's input is known for every step before this
  , prAcked :: !Int                   -- ^ and the friend knows this player's for every step before this
  , prAhead, prTheirAhead :: !Float   -- ^ how many steps each seems to be ahead of the other; see 'lead'
  , prSince :: !Int                   -- ^ steps since it last waited to let the friend catch up
  , prSums, prTheirSums :: !(IM.IntMap Word64)
  , prParted :: !(Maybe Int)
  , prReplayed :: !Int
  }

-- | What the two send each other, after every step or so. Input goes on being
-- sent until the other side has said that it knows it, so nothing has to be
-- asked for again.
data Packet = Packet
  { pkFrom :: !Int                    -- ^ the step that the first input is for
  , pkInputs :: [Input]
  , pkKnown :: !Int                   -- ^ the sender knows the receiver's input before this step
  , pkNow :: !Int                     -- ^ steps that the sender has played
  , pkAhead :: !Float
  , pkSums :: [(Int, Word64)]         -- ^ 'checksum's of some settled games, by step
  } deriving (Eq, Show, Read)

-- | How many steps a copy plays on without word from the other, before it waits.
window :: Int
window = 30

-- | How many inputs go into a packet at most, so that it fits into a datagram.
-- If more are waiting, the oldest go first.
most :: Int
most = 38

-- | How many steps apart the games are that get compared.
checkEvery :: Int
checkEvery = 60

-- | Start as one of two players in a game that both copies have. It does not
-- matter whose view it is.
linked :: Int -> World -> Game -> Peer
linked self w g = Peer
  { prSelf = self, prFriend = fromMaybe self (find (/= self) (party g)), prNow = 0, prMoments = IM.singleton 0 (Moment (worldFor w g) (seenBy self g))
  , prMine = IM.empty, prTheirs = IM.empty, prGuesses = IM.empty, prKnown = 0, prAcked = 0
  , prAhead = 0, prTheirAhead = 0, prSince = 0, prSums = IM.empty, prTheirSums = IM.empty, prParted = Nothing, prReplayed = 0 }

-- | The game as this player sees it now.
present :: Peer -> (World, Game)
present p = let Moment w g = momentAt (prNow p) p in (w, g)

momentAt :: Int -> Peer -> Moment
momentAt n p = prMoments p IM.! n

-- | One step before the present, for as long as there was one.
earlier :: Peer -> Game
earlier p = let Moment _ g = IM.findWithDefault (momentAt (prNow p) p) (prNow p - 1) (prMoments p) in g

-- | Is it so long since the friend's last input that nothing more can be played?
overdue :: Peer -> Bool
overdue p = prNow p - prKnown p >= window

-- | Steps played so far, and steps that had to be played over again.
played, replayed :: Peer -> Int
played = prNow
replayed = prReplayed

-- | The last game that nothing can change any more, and the step it is before.
settled :: Peer -> (Int, Game)
settled p = let n = settledSteps p; Moment _ g = momentAt n p in (n, g)

settledSteps :: Peer -> Int
settledSteps p = min (prNow p) (prKnown p)

-- | The first step at which the two copies are known to have been different, if
-- they ever were. That is always a fault in the rules, or in one of the machines.
partedAt :: Peer -> Maybe Int
partedAt = prParted

-- | Play one step, unless it is better to wait: because the friend has not been
-- heard of for too long, or to let them catch up. Tells whether it did. If not,
-- the input should be kept for the next time.
play :: Input -> Peer -> (Bool, Peer)
play inp p
  | overdue p = (False, p)
  | lead p >= 1, prSince p >= 10 = (False, p { prSince = 0 })
  | otherwise = (True, tidy (onward (prNow p) p { prMine = IM.insert (prNow p) inp (prMine p), prSince = prSince p + 1 }))

-- | How far ahead of the friend this copy really is. Each side sees the other
-- as it was a while ago, so both seem to be ahead by the lag, and that cancels
-- out.
lead :: Peer -> Float
lead p = (prAhead p - prTheirAhead p) / 2

-- | Play a step for which there is a moment and this player's input.
onward :: Int -> Peer -> Peer
onward n p = moment `seq` p { prNow = n + 1, prMoments = IM.insert (n + 1) moment (prMoments p), prGuesses = if n < prKnown p then prGuesses p else IM.insert n theirs (prGuesses p) }
  where
    Moment w g = momentAt n p
    theirs = friendAt n p
    g' = stepAll w stepTime (M.fromList [(prSelf p, prMine p IM.! n), (prFriend p, theirs)]) g
    moment = firm g' `seq` Moment (worldAfter w g' p) g'

-- | The friend's input for a step, or else the best guess.
friendAt :: Int -> Peer -> Input
friendAt n p
  | n < prKnown p = prTheirs p IM.! n
  | otherwise = maybe noInput held (IM.lookup (prKnown p - 1) (prTheirs p))

-- | Building a crypt takes a while, so one that was already built before going
-- back is used again.
worldAfter :: World -> Game -> Peer -> World
worldAfter w g p
  | wSpec w' == wSpec w = w
  | otherwise = fromMaybe w' (find ((== wSpec w') . wSpec) [ v | Moment v _ <- IM.elems (prMoments p) ])
  where w' = worldFor w g

-- | What to send to the friend now.
packet :: Peer -> Packet
packet p = Packet
  { pkFrom = prAcked p, pkInputs = take most (IM.elems (snd (IM.split (prAcked p - 1) (prMine p)))), pkKnown = prKnown p, pkNow = prNow p
  , pkAhead = prAhead p, pkSums = IM.toList (prSums p) }

-- | Take in whatever has arrived, and put right what was guessed wrong. All at
-- once is best, since then it is played over only once.
receive :: [Packet] -> Peer -> Peer
receive [] p = p
receive ps p0 = compared (tidy (if IM.null wrong then p else redone (fst (IM.findMin wrong)) p))
  where
    p = foldl' heard p0 ps
    -- Guesses that turned out to be something else.
    wrong = IM.filterWithKey (\n guess -> n < prKnown p && prTheirs p IM.! n /= guess) (prGuesses p)

heard :: Peer -> Packet -> Peer
heard p k = p
  { prTheirs = IM.union (prTheirs p) (IM.fromList new), prKnown = prKnown p + length new
  , prAcked = max (prAcked p) (min (prNow p) (pkKnown k))
  -- Lag varies, so this only follows it slowly.
  , prAhead = follow (prAhead p) (fromIntegral (prNow p - pkNow k)), prTheirAhead = follow (prTheirAhead p) (pkAhead k)
  , prTheirSums = IM.union (prTheirSums p) (IM.fromList [ s | s@(n, _) <- pkSums k, n > maybe 0 fst (IM.lookupMin (prSums p)) - 1 ]) }
  where
    -- Nobody can honestly be further ahead than this.
    new = if pkFrom k > prKnown p then [] else takeWhile ((< prNow p + 4 * window) . fst) (drop (prKnown p - pkFrom k) (zip [pkFrom k ..] (pkInputs k)))
    follow a b = a + (b - a) * 0.1

-- | Play again from some step up to the present.
redone :: Int -> Peer -> Peer
redone n p = foldl' (flip onward) p { prReplayed = prReplayed p + prNow p - n } [n .. prNow p - 1]

-- | Forget what is no longer needed, now that more is settled, and note what
-- some of the settled games were like.
tidy :: Peer -> Peer
tidy p = p
  { prMoments = from (done - 1) (prMoments p), prGuesses = from done (prGuesses p)
  , prTheirs = from (done - 1) (prTheirs p), prMine = from (min done (prAcked p)) (prMine p)
  , prSums = recent (IM.union (prSums p) sums) }
  where
    done = settledSteps p
    from n m = let (_, at, after) = IM.splitLookup n m in maybe after (\x -> IM.insert n x after) at
    sums = IM.fromList [ (n, checksum g) | (n, Moment _ g) <- IM.toList (fst (IM.split (done + 1) (prMoments p))), n `mod` checkEvery == 0, IM.notMember n (prSums p) ]
    recent m = if IM.size m > 4 then recent (IM.deleteMin m) else m

compared :: Peer -> Peer
compared p = case prParted p of
  Just _ -> p
  Nothing -> p { prParted = fst <$> IM.lookupMin (IM.filter id (IM.intersectionWith (/=) (prSums p) (prTheirSums p)))
               , prTheirSums = IM.filterWithKey (\n _ -> IM.notMember n (prSums p)) (prTheirSums p) }

-- | A number that two games share only if they are the same to the last digit,
-- whoever's view each is.
checksum :: Game -> Word64
checksum g = foldl' (\h c -> (h `xor` fromIntegral (ord c)) * 1099511628211) 14695981039346656037 (show (seenBy (minimum (party g)) g))

-- | Work a game out far enough that nothing is put off from step to step.
firm :: Game -> ()
firm g = all' (concat (M.elems (gMobs g))) `seq` all' (concat (M.elems (gItems g))) `seq` all' (gShots g) `seq` all' (map snd (gLog g)) `seq` all' (M.elems (gFellows g)) `seq` gPlayer g `seq` ()
  where all' = foldr seq ()
