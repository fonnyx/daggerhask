-- | A line to a friend's machine over the network, by UDP. Who is there, and
-- what the two say to each other, is worked out in "Daggerhask.Bond".
--
-- Nothing is secret, but whoever does not know the number that the two agreed
-- on when they met cannot meddle.
module Daggerhask.Line (Line, Role (..), usualPort, address, open, listen, tell, hand, handing, hosts, begins, silence, leave, close) where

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

import Daggerhask.Bond
import Daggerhask.Message
import Daggerhask.Rollback (Packet)

data Role
  = Host !Int           -- ^ on this port
  | Join String !Int    -- ^ whoever hosts at this address and port

data Line = Line
  { lnSocket :: Socket
  , lnReader :: ThreadId
  , lnInbox :: IORef (Int, [(SockAddr, B.ByteString)])  -- ^ how many, and latest first
  , lnBond :: IORef (Bond SockAddr)
  }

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
      Host port -> "Cannot listen on port " ++ show port ++ ": " ++ show (e :: IOException)
      Join host _ -> "Cannot find " ++ host ++ ": " ++ show e
    start sock = do
      bond <- case role of
        Host port -> hosting <$ bind sock (SockAddrInet (fromIntegral port) 0)
        Join host port -> do
          found <- getAddrInfo (Just defaultHints { addrFamily = AF_INET, addrSocketType = Datagram }) (Just host) (Just (show port))
          to <- case found of
            a : _ -> pure (addrAddress a)
            [] -> ioError (userError "no such address")
          bind sock (SockAddrInet 0 0)
          (`joining` to) <$> anyNumber
      inbox <- newIORef (0, [])
      reader <- forkIO . forever $ try (recvFrom sock 2048) >>= \r -> case r of
        -- Nobody may be listening for a while. Then the latest message is
        -- enough, for it repeats whatever was not yet known to have arrived.
        Right (bytes, from) -> atomicModifyIORef' inbox (\(n, ms) -> (if n >= 256 then (1, [(from, bytes)]) else (n + 1, (from, bytes) : ms), ()))
        Left e -> const (threadDelay 20000) (e :: IOException)
      Line sock reader inbox <$> newIORef bond

anyNumber :: IO Word64
anyNumber = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 <$> withBinaryFile "/dev/urandom" ReadMode (`B.hGet` 8)

-- | What has come of it since the last time, in the order that it arrived. Call
-- it often, even while nobody is there, for it also does the calling.
listen :: Line -> IO [Report]
listen line = do
  ms <- atomicModifyIORef' (lnInbox line) (\(_, ms) -> ((0, []), reverse ms))
  reports <- concat <$> mapM (\(from, bytes) -> maybe (pure []) (got from) (unpack bytes)) ms
  now <- getMonotonicTime
  (out, bond) <- tick now <$> readIORef (lnBond line)
  writeIORef (lnBond line) bond
  reports <$ send line out
  where
    got from m = do
      now <- getMonotonicTime
      key <- case m of Hello {} -> anyNumber; _ -> pure 0
      (reports, out, bond) <- hear key now from m <$> readIORef (lnBond line)
      writeIORef (lnBond line) bond
      reports <$ send line out

-- | Failing to send is no worse than a message lost on the way.
send :: Line -> [(SockAddr, Message)] -> IO ()
send line = mapM_ (\(to, m) -> void (try (sendTo (lnSocket line) (pack m) to) :: IO (Either IOException Int)))

tell :: Line -> Packet -> IO ()
tell line p = readIORef (lnBond line) >>= send line . news p

-- | Give the friend a game to go on from, and find out whether it is still on its way.
hand :: Line -> Reason -> B.ByteString -> IO ()
hand line why bytes = modifyIORef' (lnBond line) (give why bytes)

handing :: Line -> IO Bool
handing line = giving <$> readIORef (lnBond line)

-- | Is this the one that can be found?
hosts :: Line -> IO Bool
hosts line = isHost <$> readIORef (lnBond line)

-- | See 'begun'.
begins :: Line -> Bool -> IO ()
begins line yes = modifyIORef' (lnBond line) (begun yes)

-- | Seconds since the friend was last heard.
silence :: Line -> IO Double
silence line = silentFor <$> getMonotonicTime <*> readIORef (lnBond line)

-- | Do without the friend, who may come back if this is the host.
leave :: Line -> IO ()
leave line = modifyIORef' (lnBond line) forget

-- | Hang up. That is said a few times, as it might get lost.
close :: Line -> IO ()
close line = do
  bond <- readIORef (lnBond line)
  replicateM_ 3 (send line (farewell bond))
  killThread (lnReader line)
  N.close (lnSocket line)
