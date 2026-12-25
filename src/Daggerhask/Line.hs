-- | A line to a friend's machine over the network. One player hosts, which only
-- means that they can be found, and the other joins. From then on both are
-- equals; see "Daggerhask.Rollback".
--
-- It goes by UDP, so messages may be lost, late, doubled or out of order.
-- Nothing is secret, but whoever does not know the number that the two agreed
-- on when they met cannot meddle.
module Daggerhask.Line (Line, Role (..), Report (..), usualPort, address, open, listen, tell, silence, close) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (forever, replicateM_, void)
import qualified Data.ByteString as B
import Data.IORef
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Network.Socket hiding (close, listen)
import qualified Network.Socket as N
import Network.Socket.ByteString (recvFrom, sendTo)
import System.IO (IOMode (ReadMode), withBinaryFile)
import Text.Read (readMaybe)

import Daggerhask.Message
import Daggerhask.Rollback (Packet)

data Role
  = Host !Int !Int      -- ^ on this port, with this seed
  | Join String !Int    -- ^ whoever hosts at this address and port

data Line = Line
  { lnSocket :: Socket
  , lnReader :: ThreadId
  , lnInbox :: IORef (Int, [(SockAddr, B.ByteString)])  -- ^ how many, and latest first
  , lnStage :: IORef Stage
  , lnHeard :: IORef Double                      -- ^ when the friend was last heard
  }

data Stage
  = Waiting !Int                          -- ^ for anyone to call, with the seed
  | Answered !Int !SockAddr !Word64 !Word64  -- ^ the seed, who called, their number and the meeting's
  | Calling !SockAddr !Word64 !Double     -- ^ whom, with what number, and when last
  | Meeting !SockAddr !Word64 (Maybe (Word64, Int))  -- ^ with whom, the meeting's number, and what to tell them if they still call
  | Over

data Report
  = Met !Int !Int     -- ^ the two have found each other. Which player this is, and the seed of their game
  | Heard Packet
  | HungUp            -- ^ the friend hung up
  | Refused String
  deriving (Eq, Show)

usualPort :: Int
usualPort = 27272

-- | An address with or without a port after it.
address :: String -> Maybe (String, Int)
address s = case break (== ':') s of
  ("", _) -> Nothing
  (host, "") -> Just (host, usualPort)
  (host, _ : port) | Just n <- readMaybe port, n > 0, n < 65536 -> Just (host, n)
  _ -> Nothing

-- | Or why it cannot be done.
open :: Role -> IO (Either String Line)
open role = either (Left . explained) Right <$> try (bracketOnError (socket AF_INET Datagram defaultProtocol) N.close start)
  where
    explained e = case role of
      Host port _ -> "Cannot listen on port " ++ show port ++ ": " ++ show (e :: IOException)
      Join host _ -> "Cannot find " ++ host ++ ": " ++ show e
    start sock = do
      stage <- case role of
        Host port seed -> Waiting seed <$ bind sock (SockAddrInet (fromIntegral port) 0)
        Join host port -> do
          found <- getAddrInfo (Just defaultHints { addrFamily = AF_INET, addrSocketType = Datagram }) (Just host) (Just (show port))
          to <- case found of
            a : _ -> pure (addrAddress a)
            [] -> ioError (userError "no such address")
          bind sock (SockAddrInet 0 0)
          (\n -> Calling to n (-1)) <$> anyNumber
      inbox <- newIORef (0, [])
      reader <- forkIO . forever $ try (recvFrom sock 2048) >>= \r -> case r of
        -- Nobody may be listening for a while. Then the latest message is
        -- enough, for it repeats whatever was not yet known to have arrived.
        Right (bytes, from) -> atomicModifyIORef' inbox (\(n, ms) -> (if n >= 256 then (1, [(from, bytes)]) else (n + 1, (from, bytes) : ms), ()))
        Left e -> const (threadDelay 20000) (e :: IOException)
      Line sock reader inbox <$> newIORef stage <*> (getMonotonicTime >>= newIORef)

anyNumber :: IO Word64
anyNumber = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 <$> withBinaryFile "/dev/urandom" ReadMode (`B.hGet` 8)

-- | What has come of it since the last time, in the order that it arrived. Call
-- it often, even while nobody is there yet, for it also does the calling.
listen :: Line -> IO [Report]
listen line = do
  now <- getMonotonicTime
  called <- readIORef (lnStage line)
  case called of
    Calling to n before | now - before > 0.25 -> send line to (Hello version n) >> writeIORef (lnStage line) (Calling to n now)
    _ -> pure ()
  ms <- atomicModifyIORef' (lnInbox line) (\(_, ms) -> ((0, []), reverse ms))
  concat <$> mapM (\(from, bytes) -> maybe (pure []) (got now from) (unpack bytes)) ms
  where
    become = writeIORef (lnStage line)
    got now from m = readIORef (lnStage line) >>= \stage -> case (stage, m) of
      (Waiting seed, Hello v n) -> answer seed from v n
      -- They may have given up and be trying again.
      (Answered seed to theirs key, Hello v n) | from == to && n == theirs && v == version -> [] <$ send line from (Welcome n key seed)
                                               | otherwise -> answer seed from v n
      (Answered seed to theirs key, News k p) | from == to, k == key -> [Met 0 seed, Heard p] <$ (become (Meeting to key (Just (theirs, seed))) >> writeIORef (lnHeard line) now)
      (Calling to n _, Welcome n' key seed) | from == to, n' == n -> [Met 1 seed] <$ (become (Meeting to key Nothing) >> writeIORef (lnHeard line) now)
      (Calling to n _, Unlike n') | from == to, n' == n -> [Refused "The two of you have different versions of the game."] <$ become Over
      (Meeting to key (Just (n, seed)), Hello _ n') | from == to, n' == n -> [] <$ send line to (Welcome n key seed)
      (Meeting to key _, News k p) | from == to, k == key -> [Heard p] <$ writeIORef (lnHeard line) now
      (Meeting to key _, Bye k) | from == to, k == key -> [HungUp] <$ become Over
      _ -> pure []
    answer seed from v n
      | v /= version = [] <$ send line from (Unlike n)
      | otherwise = anyNumber >>= \key -> [] <$ (become (Answered seed from n key) >> send line from (Welcome n key seed))

-- | Failing to send is no worse than a message lost on the way.
send :: Line -> SockAddr -> Message -> IO ()
send line to m = void (try (sendTo (lnSocket line) (pack m) to) :: IO (Either IOException Int))

tell :: Line -> Packet -> IO ()
tell line p = readIORef (lnStage line) >>= \stage -> case stage of
  Meeting to key _ -> send line to (News key p)
  _ -> pure ()

-- | Seconds since the friend was last heard.
silence :: Line -> IO Double
silence line = (-) <$> getMonotonicTime <*> readIORef (lnHeard line)

-- | Hang up. That is said a few times, as it might get lost.
close :: Line -> IO ()
close line = do
  stage <- readIORef (lnStage line)
  case stage of
    Meeting to key _ -> replicateM_ 3 (send line to (Bye key))
    _ -> pure ()
  writeIORef (lnStage line) Over
  killThread (lnReader line)
  N.close (lnSocket line)
