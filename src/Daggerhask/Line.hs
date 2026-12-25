-- | A line to a friend's machine over the network, by UDP. Who is there, and
-- what the two say to each other, is worked out in "Daggerhask.Bond".
--
-- Nothing is secret, but whoever does not know the number that the two agreed
-- on when they met cannot meddle.
--
-- There are two ways to find each other. In the same house, or wherever the
-- host can be reached as it is, whoever joins only needs the host's address.
-- Otherwise both ask public servers how the world sees them ("Daggerhask.Stun"),
-- and tell each other in a 'Code'.
module Daggerhask.Line (Line, Role (..), usualPort, usualServers, address, open, online, code, befriend, trouble, listen, tell, hand, handing, hosts, begins, silence, leave, close) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (forM_, replicateM_, unless, void)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Network.Socket hiding (close, listen)
import qualified Network.Socket as N
import Network.Socket.ByteString (recvFrom, sendTo)
import System.Entropy (getEntropy)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Daggerhask.Bond hiding (seeking)
import qualified Daggerhask.Bond as Bond
import Daggerhask.Code
import Daggerhask.Message
import Daggerhask.Rollback (Packet)
import Daggerhask.Stun (Outside, Seek)
import qualified Daggerhask.Stun as Stun

data Role
  = Host !Int           -- ^ on this port
  | Join String !Int    -- ^ whoever hosts at this address and port
  | Online !Bool [(String, Int)]  -- ^ through routers, by swapping codes: whether to host, and the STUN servers to ask

data Line = Line
  { lnSocket :: Socket
  , lnClosed :: IORef Bool
  , lnEnded :: MVar ()  -- ^ filled once nobody reads from the socket any more
  , lnInbox :: IORef (Int, [(SockAddr, B.ByteString)])  -- ^ how many, and latest first
  , lnBond :: IORef (Bond SockAddr)
  , lnOnline :: Maybe Abroad
  }

-- | What it takes to be found from outside.
data Abroad = Abroad
  { abPass :: !Word64
  , abPort :: !PortNumber
  , abSince :: IORef (Maybe Double)        -- ^ when the first server was asked
  , abInside :: IORef (Maybe HostAddress)  -- ^ this machine's address within the house
  , abSeek :: IORef Seek
  }

usualPort :: Int
usualPort = 27272

-- | Two, for only by comparing can one tell whether a friend will see the same.
usualServers :: [(String, Int)]
usualServers = [("stun.l.google.com", 19302), ("stun.cloudflare.com", 3478)]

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
      Online _ _ -> "Cannot use the network: " ++ show e
    start sock = do
      bond <- case role of
        Host port -> hosting <$ bind sock (SockAddrInet (fromIntegral port) 0)
        Join host port -> do
          to <- resolved host port
          bind sock (SockAddrInet 0 0)
          (`joining` to) <$> anyNumber
        Online hosts' _ -> do
          -- The same port each time, if it is free. Then a router may well give
          -- a game that is started again the same address as before.
          usual <- try (bind sock (SockAddrInet (fromIntegral usualPort) 0)) :: IO (Either IOException ())
          either (const (bind sock (SockAddrInet 0 0))) pure usual
          if hosts' then pure hosting else waiting <$> anyNumber
      closed <- newIORef False
      inbox <- newIORef (0, [])
      ended <- newEmptyMVar
      let reading = readIORef closed >>= \over -> if over then putMVar ended () else once >> reading
          once = try (recvFrom sock 2048) >>= \r -> case r of
            -- Nobody may be listening for a while. Then the latest message is
            -- enough, for it repeats whatever was not yet known to have arrived.
            Right (bytes, from) -> atomicModifyIORef' inbox (\(n, ms) -> (if n >= 256 then (1, [(from, bytes)]) else (n + 1, (from, bytes) : ms), ()))
            -- On Windows it is an error if something sent earlier was turned away.
            Left e -> const (threadDelay 1000) (e :: IOException)
      _ <- forkIO reading
      case role of
        Online _ servers -> do
          pass <- anyNumber
          here <- Abroad pass <$> socketPort sock <*> newIORef Nothing <*> newIORef Nothing <*> (anyNumber >>= newIORef . Stun.seeking)
          forM_ servers $ \s -> forkIO (meetServer closed here s)
          (\b -> Line sock closed ended inbox b (Just here)) <$> newIORef (guarded pass bond)
        _ -> (\b -> Line sock closed ended inbox b Nothing) <$> newIORef bond

-- | Find a server, which takes a while, and may not work before the network does.
meetServer :: IORef Bool -> Abroad -> (String, Int) -> IO ()
meetServer closed here (host, port) = do
  found <- try (resolved host port)
  over <- readIORef closed
  unless over $ case found of
    Right at -> do
      inside <- addressToward at
      atomicModifyIORef' (abInside here) (\old -> (maybe inside Just old, ()))
      atomicModifyIORef' (abSeek here) (\s -> (Stun.server at s, ()))
    Left e -> const (threadDelay 5000000 >> meetServer closed here (host, port)) (e :: IOException)

resolved :: String -> Int -> IO SockAddr
resolved host port = do
  found <- getAddrInfo (Just defaultHints { addrFamily = AF_INET, addrSocketType = Datagram }) (Just host) (Just (show port))
  case found of
    a : _ -> pure (addrAddress a)
    [] -> ioError (userError "no such address")

-- | Which of this machine's addresses faces another. Nothing is sent for that.
addressToward :: SockAddr -> IO (Maybe HostAddress)
addressToward at = do
  r <- try (bracket (socket AF_INET Datagram defaultProtocol) N.close (\s -> connect s at >> getSocketName s))
  pure (case r :: Either IOException SockAddr of
    Right (SockAddrInet _ host) -> Just host
    _ -> Nothing)

-- | That nobody can guess.
anyNumber :: IO Word64
anyNumber = B.foldl' (\n b -> n * 256 + fromIntegral b) 0 <$> getEntropy 8

-- | What has come of it since the last time, in the order that it arrived. Call
-- it often, even while nobody is there, for it also does the calling.
listen :: Line -> IO [Report]
listen line = do
  ms <- atomicModifyIORef' (lnInbox line) (\(_, ms) -> ((0, []), reverse ms))
  reports <- concat <$> mapM (\(from, bytes) -> maybe ([] <$ answer from bytes) (got from) (unpack bytes)) ms
  now <- getMonotonicTime
  forM_ (lnOnline line) $ \here -> do
    -- While there is a friend, playing keeps the router's memory fresh.
    busy <- (\b -> bonded b && silentFor now b <= patience) <$> readIORef (lnBond line)
    atomicModifyIORef' (abSeek here) (swap . Stun.ask busy now) >>= mapM_ (\(to, bytes) -> post line to bytes)
    modifyIORef' (abSince here) (Just . maybe now id)
  (out, bond) <- tick now <$> readIORef (lnBond line)
  writeIORef (lnBond line) bond
  reports <$ send line out
  where
    swap (a, b) = (b, a)
    answer from bytes = sequence_ [ atomicModifyIORef' (abSeek here) (\s -> (Stun.answered from m s, ())) | Just here <- [lnOnline line], Just m <- [Stun.decode bytes] ]
    got from m = do
      now <- getMonotonicTime
      key <- case m of Hello {} -> anyNumber; _ -> pure 0
      (reports, out, bond) <- hear key now from m <$> readIORef (lnBond line)
      writeIORef (lnBond line) bond
      reports <$ send line out

-- | Failing to send is no worse than a message lost on the way.
send :: Line -> [(SockAddr, Message)] -> IO ()
send line = mapM_ (\(to, m) -> post line to (pack m))

post :: Line -> SockAddr -> B.ByteString -> IO ()
post line to bytes = void (try (sendTo (lnSocket line) bytes to) :: IO (Either IOException Int))

-- | Do the two find each other by swapping codes?
online :: Line -> Bool
online = isJust . lnOnline

-- | What to tell the friend, once it is known, and what the servers make of this
-- machine. It can change, if the router or the network does.
code :: Line -> IO (Maybe (Code, Outside))
code line = case lnOnline line of
  Nothing -> pure Nothing
  Just here -> do
    now <- getMonotonicTime
    seek <- readIORef (abSeek here)
    inside <- readIORef (abInside here)
    since <- readIORef (abSince here)
    let places = take mostPlaces (nub (Stun.seen seek ++ [ SockAddrInet (abPort here) host | Just host <- [inside] ]))
    pure (if null places || not (Stun.asked 2 seek) && maybe True ((< 3) . (now -)) since then Nothing else Just (Code (abPass here) places, Stun.outside seek))

-- | Look for the friend who has sent this code. Or why not.
befriend :: Line -> String -> IO (Maybe String)
befriend line text = case (readCode text, lnOnline line) of
  (Just c, Just here)
    | cdPass c == abPass here -> pure (Just "That is your own code. Paste your friend's.")
    | otherwise -> Nothing <$ (getMonotonicTime >>= \now -> modifyIORef' (lnBond line) (Bond.seeking now (cdPass c) (cdPlaces c)))
  _ -> pure (Just "That is not a whole code.")

-- | What may be wrong, if the friend has been looked for in vain.
trouble :: Line -> IO (Maybe Amiss)
trouble line = amiss <$> getMonotonicTime <*> readIORef (lnBond line)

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
  -- The reading has to end first, or it might go on with whatever socket is
  -- opened next, under the same number. On Windows only a message can end it,
  -- so this sends itself one.
  writeIORef (lnClosed line) True
  port <- try (socketPort (lnSocket line))
  case port of
    Right p -> post line (SockAddrInet p (tupleToHostAddress (127, 0, 0, 1))) B.empty >> void (timeout 200000 (takeMVar (lnEnded line)))
    Left e -> const (pure ()) (e :: IOException)  -- closed before
  N.close (lnSocket line)
