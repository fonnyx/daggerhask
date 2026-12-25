-- | How two games find each other, part, and find each other again. One hosts,
-- which means that it can be found, and the other joins by calling it.
--
-- Whenever the two have to start from the same game, one of them gives it to
-- the other whole: when they meet, when either loads a game or starts over, and
-- when they have come to differ. Each time begins a new round, and packets of
-- any other round count for nothing.
--
-- This is pure, and knows nothing of networks: "Daggerhask.Line" does the
-- sending. Messages may be lost, late, doubled or out of order.
module Daggerhask.Bond (Bond, Report (..), hosting, joining, hear, tick, give, giving, isHost, bonded, news, forget, farewell, begun, silentFor, patience) where

import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)

import Daggerhask.Message
import Daggerhask.Rollback (Packet)

data Report
  = Met !Bool                    -- ^ the two have found each other. Whether it is up to this side to give the game
  | Given !Reason !B.ByteString  -- ^ the friend's game, to go on from
  | Heard Packet
  | HungUp
  | Refused String
  deriving (Eq, Show)

-- | With whom, at some address. Nobody else knows the key, so only they can
-- have sent what comes with it. The nonce is what the caller made up, and stays the
-- same for as long as their program runs.
data Meeting a = Meeting { meAt :: !a, meKey, meNonce :: !Word64, meLead :: !Bool }

data Bond a = Bond
  { boCalls :: !(Maybe a)               -- ^ whom to call, or nobody for a host
  , boNonce :: !Word64
  , boCalled :: !Double                 -- ^ when last
  , boBegun :: !Bool
  , boMeeting :: !(Maybe (Meeting a))
  , boOffer :: !(Maybe (Meeting a))     -- ^ to someone who called, and may never have heard the answer
  , boHeard :: !Double                  -- ^ when the friend was last heard
  , boRound :: !Int
  , boGiving :: !(Maybe Giving)
  , boTaking :: !(Maybe (Int, Reason, Int, IM.IntMap B.ByteString))  -- ^ the round, why, how many parts, and those that are here
  }

data Giving = Giving
  { giReason :: !Reason
  , giCount :: !Int
  , giLeft :: !(IM.IntMap (Double, B.ByteString)) }  -- ^ parts that may not have arrived, and when each was last sent

blank :: Bond a
blank = Bond Nothing 0 (-1) False Nothing Nothing 0 0 Nothing Nothing

-- | Wait to be called.
hosting :: Bond a
hosting = blank

-- | Call someone, with a number that nobody could guess.
joining :: Word64 -> a -> Bond a
joining nonce at = blank { boCalls = Just at, boNonce = nonce }

-- | Say whether there is a game here that is worth keeping. If only one of two
-- has one when they meet, they play that; if both have, the host's.
begun :: Bool -> Bond a -> Bond a
begun yes b = b { boBegun = yes }

-- | After so many seconds without a word, a friend may have to call again.
patience :: Double
patience = 2

silentFor :: Double -> Bond a -> Double
silentFor now b = now - boHeard b

-- | Is there a friend now?
bonded :: Bond a -> Bool
bonded = isJust . boMeeting

-- | Take in a message from somewhere, at some time in seconds. The number is for
-- a new key, and must be another each time that nobody could guess. Gives what
-- came of it, and what to send to whom.
hear :: Eq a => Word64 -> Double -> a -> Message -> Bond a -> ([Report], [(a, Message)], Bond a)
hear key now from m b = case m of
  Hello v n has
    | isJust (boCalls b) -> nothing
    | v /= version -> ([], [(from, Unlike n)], b)
    | Just k <- boMeeting b, meNonce k == n -> ([], [(from, welcome k)], b)
    -- Nobody else gets in between, but whoever has to start their program
    -- again calls with another number.
    | bonded b, silentFor now b <= patience -> nothing
    | Just k <- boOffer b, meNonce k == n -> ([], [(from, welcome k)], b)
    | otherwise -> let k = Meeting from key n (boBegun b || not has) in ([], [(from, welcome k)], b { boOffer = Just k })
  Welcome n k lead
    | boCalls b == Just from, n == boNonce b, fmap meKey (boMeeting b) /= Just k -> ([Met lead], [], met (Meeting from k n lead))
  Unlike n
    | boCalls b == Just from, n == boNonce b, isNothing (boMeeting b) || silentFor now b > patience -> ([Refused "The two of you have different versions of the game."], [], b)
  News k r p -> keyed k $ \c -> if r == boRound c then ([Heard p], [], c { boGiving = Nothing }) else ([], [], c)
  Part k r why count i bytes -> keyed k $ \c -> case () of
    _ | r <= boRound c -> ([], [(from, Got k r (IS.fromDistinctAscList [0 .. count - 1]))], c)
      | IM.size here < count -> ([], [(from, Got k r (IM.keysSet here))], c { boTaking = Just (r, why, count, here) })
      | otherwise -> ([Given why (B.concat (IM.elems here))], [(from, Got k r (IM.keysSet here))], c { boRound = r, boTaking = Nothing, boGiving = Nothing })
      where here = IM.insert i bytes (case boTaking c of Just (r', _, n, ps) | r' == r, n == count -> ps; _ -> IM.empty)
  Got k r there -> keyed k $ \c -> case boGiving c of
    Just g | r == boRound c, left <- IM.withoutKeys (giLeft g) there -> ([], [], c { boGiving = if IM.null left then Nothing else Just g { giLeft = left } })
    _ -> ([], [], c)
  Bye k -> keyed k $ \c -> ([HungUp], [], c { boMeeting = Nothing, boGiving = Nothing, boTaking = Nothing })
  _ -> nothing
  where
    nothing = ([], [], b)
    welcome k = Welcome (meNonce k) (meKey k) (not (meLead k))
    met k = b { boMeeting = Just k, boOffer = Nothing, boHeard = now, boRound = 0, boGiving = Nothing, boTaking = Nothing }
    keyed k f
      -- A friend's address can change along the way.
      | Just c <- boMeeting b, meKey c == k = f b { boMeeting = Just c { meAt = from }, boHeard = now }
      | Just c <- boOffer b, meKey c == k = let (rs, out, b') = f (met c { meAt = from }) in (Met (meLead c) : rs, out, b')
      | otherwise = nothing

-- | What there is to send by now, without having been asked. Call it often.
tick :: Double -> Bond a -> ([(a, Message)], Bond a)
tick now b = (calls ++ parts ++ here, b { boCalled = if null calls && null here then boCalled b else now, boGiving = resent <$> boGiving b })
  where
    -- Also when the line has been cut, for by now the other program may be a new one.
    calls = [ (at, Hello version (boNonce b) (boBegun b)) | Just at <- [boCalls b], if bonded b then silentFor now b > patience && now - boCalled b > 1 else now - boCalled b > 0.25 ]
    due = case boGiving b of
      Just g | bonded b -> take 16 [ (i, bytes) | (i, (at, bytes)) <- IM.toList (giLeft g), now - at > 0.25 ]
      _ -> []
    parts = [ (meAt k, Part (meKey k) (boRound b) (giReason g) (giCount g) i bytes) | Just k <- [boMeeting b], Just g <- [boGiving b], (i, bytes) <- due ]
    resent g = g { giLeft = foldr (\(i, bytes) -> IM.insert i (now, bytes)) (giLeft g) due }
    -- Until there is a game, let the friend know that somebody is there.
    here = [ (meAt k, Got (meKey k) 0 IS.empty) | Just k <- [boMeeting b], boRound b == 0, null calls, now - boCalled b > 0.1 ]

-- | Give the friend a game, and so begin a round. If both do so at once the
-- host's counts, since its rounds have the higher number.
give :: Reason -> B.ByteString -> Bond a -> Bond a
give why bytes b
  | bonded b = b { boRound = 2 * (boRound b `div` 2 + 1) + (if isHost b then 1 else 0), boGiving = Just (Giving why (length parts) (IM.fromDistinctAscList (zip [0 ..] (map ((,) (-1)) parts)))), boTaking = Nothing }
  | otherwise = b
  where
    parts = cut bytes
    cut s = case B.splitAt partSize s of (p, rest) | B.null rest -> [p]
                                                   | otherwise -> p : cut rest

-- | Is a game still on its way to the friend?
giving :: Bond a -> Bool
giving b = bonded b && isJust (boGiving b)

isHost :: Bond a -> Bool
isHost = isNothing . boCalls

news :: Packet -> Bond a -> [(a, Message)]
news p b = [ (meAt k, News (meKey k) (boRound b) p) | Just k <- [boMeeting b] ]

-- | Do without the friend from now on, though a host can be called again.
forget :: Bond a -> Bond a
forget b = b { boMeeting = Nothing, boGiving = Nothing, boTaking = Nothing }

farewell :: Bond a -> [(a, Message)]
farewell b = [ (meAt k, Bye (meKey k)) | Just k <- [boMeeting b] ]
