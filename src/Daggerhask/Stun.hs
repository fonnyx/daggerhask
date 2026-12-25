{-# LANGUAGE OverloadedStrings #-}
-- | Finding out by which address the rest of the world sees this machine: the
-- little of STUN (RFC 8489) that this takes, over UDP and IPv4.
--
-- A router that shares one address among several machines gives each socket a
-- port of its own on the outside. So the asking must be done from the very
-- socket that the game is played over, and repeated, or the router forgets.
module Daggerhask.Stun
  ( Message (..), encode, decode
  , Seek, seeking, server, ask, answered, seen, asked, Outside (..), outside
  ) where

import Control.Monad (guard)
import Data.Binary.Get
import Data.Binary.Put
import Data.Bits (shiftL, shiftR, xor, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (nub)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Word (Word16, Word32, Word64)
import Network.Socket (SockAddr (..), hostAddressToTuple, tupleToHostAddress)

-- | Each with the twelve bytes that pair an answer with its question.
data Message
  = Ask B.ByteString
  | Answer B.ByteString !SockAddr  -- ^ and where the question came from
  deriving (Eq, Show)

cookie :: Word32
cookie = 0x2112A442

encode :: Message -> B.ByteString
encode m = BL.toStrict . runPut $ case m of
  Ask i -> header 0x0001 0 i
  Answer i (SockAddrInet port host) -> do
    header 0x0101 12 i
    putWord16be 0x0020 >> putWord16be 8 >> putWord16be 1
    putWord16be (fromIntegral port `xor` high cookie)
    putWord32be (word (hostAddressToTuple host) `xor` cookie)
  Answer i _ -> header 0x0101 0 i
  where
    header kind size i = putWord16be kind >> putWord16be size >> putWord32be cookie >> putByteString i
    word (a, b, c, d) = foldl (\n x -> n `shiftL` 8 .|. fromIntegral x) 0 [a, b, c, d]

high :: Word32 -> Word16
high w = fromIntegral (w `shiftR` 16)

-- | Nothing for whatever is not one of these.
decode :: B.ByteString -> Maybe Message
decode bytes = case runGetOrFail message (BL.fromStrict bytes) of
  Right (_, _, m) -> Just m
  Left _ -> Nothing
  where
    message = do
      kind <- getWord16be
      size <- getWord16be
      getWord32be >>= guard . (== cookie)
      i <- getByteString 12
      attributes <- isolate (fromIntegral size) items
      case kind of
        0x0001 -> pure (Ask i)
        0x0101 -> maybe (fail "no address") (pure . Answer i) (place attributes)
        _ -> fail "something else"
    items :: Get [(Word16, B.ByteString)]
    items = isEmpty >>= \done -> if done then pure [] else do
      kind <- getWord16be
      size <- fromIntegral <$> getWord16be
      value <- getByteString size
      skip ((-size) `mod` 4)
      ((kind, value) :) <$> items
    -- The scrambled one is better, as some routers rewrite any address of
    -- theirs that they find in passing.
    place as = listToMaybe (mapMaybe (address cookie) [ v | (0x0020, v) <- as ] ++ mapMaybe (address 0) [ v | (0x0001, v) <- as ])
    address mask v = case runGetOrFail (inet mask) (BL.fromStrict v) of
      Right (_, _, a) -> Just a
      Left _ -> Nothing
    inet mask = do
      skip 1
      getWord8 >>= guard . (== 1)
      port <- xor (high mask) <$> getWord16be
      host <- xor mask <$> getWord32be
      let part n = fromIntegral (host `shiftR` n)
      pure (SockAddrInet (fromIntegral port) (tupleToHostAddress (part 24, part 16, part 8, part 0)))

-- | Asking some servers, again and again.
data Seek = Seek
  { skNumber :: !Word64  -- ^ that nobody can guess, or anyone could answer
  , skCount :: !Word32   -- ^ questions so far
  , skServers :: [Server] }

data Server = Server { svAt :: !SockAddr, svTries :: !Int, svLast :: !Double, svSeen :: !(Maybe SockAddr) }

seeking :: Word64 -> Seek
seeking n = Seek n 0 []

-- | One more to ask.
server :: SockAddr -> Seek -> Seek
server at s
  | at `elem` map svAt (skServers s) = s
  | otherwise = s { skServers = skServers s ++ [Server at 0 (-1000) Nothing] }

-- | The questions that are due by now. Routers may forget a port that has not
-- been used for half a minute, so there is no end to it, unless whoever plays
-- keeps the port in use themselves.
ask :: Bool -> Double -> Seek -> ([(SockAddr, B.ByteString)], Seek)
ask busy now s = foldr next ([], s { skServers = [] }) (skServers s)
  where
    next v (out, t)
      | now - svLast v < wait || busy && isJust (svSeen v) = (out, t { skServers = v : skServers t })
      | otherwise = ((svAt v, encode (Ask (question (skNumber s) (skCount t)))) : out, t { skCount = skCount t + 1, skServers = v { svTries = svTries v + 1, svLast = now } : skServers t })
      where wait = if svSeen v == Nothing && svTries v < 5 then 0.5 else 10

question :: Word64 -> Word32 -> B.ByteString
question n i = BL.toStrict (runPut (putWord64be n >> putWord32be i))

-- | Take in an answer, if it is one to a question that was put to that server.
answered :: SockAddr -> Message -> Seek -> Seek
answered from m s = case m of
  Answer i at | (n, c) <- B.splitAt 8 i, n == B.take 8 (question (skNumber s) 0), number c < skCount s ->
    s { skServers = [ if svAt v == from then v { svSeen = Just at } else v | v <- skServers s ] }
  _ -> s
  where number = B.foldl' (\k b -> k * 256 + fromIntegral b) 0

-- | How this machine was seen, by each server that has answered.
seen :: Seek -> [SockAddr]
seen = mapMaybe svSeen . skServers

-- | Have this many servers answered?
asked :: Int -> Seek -> Bool
asked n s = length (seen s) >= n

-- | What the router makes of this machine's address.
data Outside
  = Steady   -- ^ the same for everyone, so a friend can use it too
  | Varying  -- ^ another for everyone ("symmetric"), so that a friend cannot know theirs
  | Unsure   -- ^ only one has answered
  | Unseen   -- ^ or nobody
  deriving (Eq, Show)

outside :: Seek -> Outside
outside s = case (length (seen s), length (nub (seen s))) of
  (0, _) -> Unseen
  (1, _) -> Unsure
  (_, 1) -> Steady
  _ -> Varying
