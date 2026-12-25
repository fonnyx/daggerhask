{-# LANGUAGE OverloadedStrings, TemplateHaskell #-}
-- | What two linked games say to each other, packed small enough for one
-- datagram each. They come from outside, so whatever is not exactly as it should
-- be is thrown away.
module Daggerhask.Message (Message (..), Reason (..), pack, unpack, version, largest, partSize) where

import Control.Monad (guard, replicateM, unless)
import Data.Binary.Get
import Data.Binary.Put
import Data.Bits (setBit, shiftR, testBit)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntSet as IS
import Data.Maybe (isJust)
import Data.Word (Word32, Word64)

import Daggerhask.Embed (fingerprint)
import Daggerhask.Game
import Daggerhask.Rollback (Packet (..))

data Message
  = Hello !Word64 !Word64 !Bool !Word64  -- ^ from whoever joins: their 'version', a number that they made up, whether they have a game to go on with, and the host's pass
  | Welcome !Word64 !Word64 !Bool  -- ^ from the host: that number, one for this meeting, and whether it is up to the caller to give the game
  | Unlike !Word64                 -- ^ from the host: the caller's number, as their versions differ
  | Knock !Word64                  -- ^ from the host, with the friend's pass, so that the host's own router lets the friend in
  -- From here on, all begin with the meeting's number.
  | News !Word64 !Int !Packet      -- ^ in some round
  | Part !Word64 !Int !Reason !Int !Int !B.ByteString  -- ^ of the game that a round starts from: why there is one, how many parts, and which this is
  | Got !Word64 !Int !IS.IntSet    -- ^ the parts of a round's game that have arrived
  | Bye !Word64
  deriving (Eq, Show)

-- | Why a new round begins.
data Reason = Joining | Reloading | StartingOver | Mending
  deriving (Eq, Show, Enum, Bounded)

-- | Differs between any two versions of the game's code. Two games stay alike
-- only if they go by the very same rules.
version :: Word64
version = $(fingerprint "src")

-- | Bytes in a message at most, which nearly every network carries in one piece.
largest :: Int
largest = 1232

-- | Bytes of a game in one message, and how many of those a game may take. Real
-- ones need about twenty.
partSize, mostParts :: Int
partSize = 1100
mostParts = 1000

pack :: Message -> B.ByteString
pack m = BL.toStrict . runPut $ putByteString "DGHK" >> case m of
  Hello v n has pass -> putWord8 0 >> putWord64le v >> putWord64le n >> whether has >> putWord64le pass
  Welcome n k lead -> putWord8 1 >> putWord64le n >> putWord64le k >> whether lead
  Unlike n -> putWord8 2 >> putWord64le n
  Knock pass -> putWord8 7 >> putWord64le pass
  News k r p -> putWord8 3 >> putWord64le k >> count r >> putPacket p
  Part k r why n i bytes -> putWord8 5 >> putWord64le k >> count r >> putWord8 (fromIntegral (fromEnum why)) >> short n >> short i >> short (B.length bytes) >> putByteString bytes
  Got k r there -> putWord8 6 >> putWord64le k >> count r >> let n = maybe 0 ((+ 1) . fst) (IS.maxView there) in short n >> mapM_ (\i -> putWord8 (foldl setBit 0 [ b | b <- [0 .. 7], IS.member (8 * i + b) there ])) [0 .. (n + 7) `div` 8 - 1]
  Bye k -> putWord8 4 >> putWord64le k
  where
    whether yes = putWord8 (if yes then 1 else 0)
    short = putWord16le . fromIntegral
    count = putWord32le . fromIntegral

unpack :: B.ByteString -> Maybe Message
unpack bytes
  | B.length bytes > largest = Nothing
  | otherwise = case runGetOrFail (message <* (isEmpty >>= guard)) (BL.fromStrict bytes) of
      Right (_, _, m) -> Just m
      Left _ -> Nothing
  where
    message = do
      magic <- getByteString 4
      guard (magic == "DGHK")
      kind <- getWord8
      case kind of
        0 -> Hello <$> getWord64le <*> getWord64le <*> whether <*> getWord64le
        1 -> Welcome <$> getWord64le <*> getWord64le <*> whether
        2 -> Unlike <$> getWord64le
        3 -> News <$> getWord64le <*> number <*> getPacket
        4 -> Bye <$> getWord64le
        7 -> Knock <$> getWord64le
        5 -> do
          k <- getWord64le; r <- number
          why <- getWord8 >>= \w -> guard (fromIntegral w <= fromEnum (maxBound :: Reason)) >> pure (toEnum (fromIntegral w))
          n <- short; i <- short
          guard (n <= mostParts && i < n)
          content <- short >>= \size -> guard (size <= partSize) >> getByteString size
          pure (Part k r why n i content)
        6 -> do
          k <- getWord64le; r <- number
          n <- short
          guard (n <= mostParts)
          bits <- replicateM ((n + 7) `div` 8) getWord8
          pure (Got k r (IS.fromDistinctAscList [ i | (j, w) <- zip [0 ..] bits, b <- [0 .. 7], testBit w b, let i = 8 * j + b, i < n ]))
        _ -> fail "no such message"
    whether = getWord8 >>= \w -> guard (w <= 1) >> pure (w == 1)
    short = fromIntegral <$> getWord16le :: Get Int

number :: Get Int
number = getWord32le >>= \n -> guard (n < 2 ^ (31 :: Int)) >> pure (fromIntegral n)

putPacket :: Packet -> Put
putPacket p = do
  count (pkFrom p) >> count (pkKnown p) >> count (pkNow p) >> putFloatle (pkAhead p)
  putWord8 (fromIntegral (length (pkSums p))) >> mapM_ (\(n, s) -> count n >> putWord64le s) (pkSums p)
  putWord8 (fromIntegral (length (pkInputs p))) >> mapM_ putInput (pkInputs p)
  where count = putWord32le . fromIntegral

getPacket :: Get Packet
getPacket = do
  from <- number; heard <- number; now <- number; ahead <- getFloatle
  guard (abs ahead < 1e6)
  sums <- getWord8 >>= \n -> guard (n <= 8) >> replicateM (fromIntegral n) ((,) <$> number <*> getWord64le)
  inputs <- getWord8 >>= \n -> replicateM (fromIntegral n) getInput
  pure (Packet from inputs heard now ahead sums)

-- | A bit for each thing pressed, and then only those numbers that are not 0.
putInput :: Input -> Put
putInput i = do
  putWord32le (foldl setBit 0 [ b | (b, True) <- zip [0 ..] (map ($ i) presses ++ map ((/= 0) . ($ i)) amounts ++ [isJust (inSwing i), isJust (inChoice i), isJust (inPick i)]) ])
  sequence_ [ putFloatle x | f <- amounts, let x = f i, x /= 0 ]
  mapM_ (putWord8 . fromIntegral . fromEnum) (inSwing i)
  mapM_ (putInt8 . fromIntegral) (inChoice i)
  mapM_ (\(x, y) -> putFloatle x >> putFloatle y) (inPick i)

presses :: [Input -> Bool]
presses = [inRun, inJump, inUse, inCast, inDrink, inSpell, inBlink, inBlinkHeld, inAimed, inGuard, inSheet, inInventory, inMap, inBack, inTravel]

amounts :: [Input -> Float]
amounts = [inForward, inStrafe, inTurn, inLook]

getInput :: Get Input
getInput = do
  flags <- getWord32le
  guard (flags `shiftR` 22 == (0 :: Word32))
  let on = testBit flags
      amount b most = if on b then getFloatle >>= \x -> x <$ guard (abs x <= most) else pure 0  -- which nothing endless passes
      whether b get = if on b then Just <$> get else pure Nothing
  forward <- amount 15 1; strafe <- amount 16 1; turn <- amount 17 1000; look <- amount 18 1000
  swing <- whether 19 (getWord8 >>= \n -> guard (n < 4) >> pure (toEnum (fromIntegral n)))
  choice <- whether 20 (fromIntegral <$> getInt8)
  pick <- whether 21 ((,) <$> direction <*> direction)
  pure (Input forward strafe turn look (on 0) (on 1) (on 2) (on 3) (on 4) (on 5) (on 6) (on 7) swing (on 8) (on 9) (on 10) (on 11) (on 12) (on 13) choice (on 14) pick)
  where direction = getFloatle >>= \x -> do { unless (abs x <= 1) (fail "too far"); pure x }
