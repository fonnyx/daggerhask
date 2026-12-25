{-# LANGUAGE OverloadedStrings #-}
-- | Checks on what two linked games send each other, on finding each other over a
-- real network, though only within this machine, and on what each player sees
-- and hears of the other.
module Meeting (meetingTests, meetingChecks) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (foldM)
import Data.Bits (complementBit)
import qualified Data.ByteString as B
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket (Family (AF_INET), SockAddr (..), SocketType (Datagram), bind, defaultProtocol, socket, tupleToHostAddress)
import qualified Network.Socket as N
import Network.Socket.ByteString (recvFrom, sendTo)
import System.Timeout (timeout)

import Daggerhask.Bond (Report (..))
import Daggerhask.Code (written)
import Daggerhask.Cues (cuesBetween)
import Daggerhask.Game
import Daggerhask.Line
import Daggerhask.Linked
import Daggerhask.Message
import Daggerhask.Noise (hash)
import Daggerhask.Pace hiding (held)
import Daggerhask.Rollback (Packet (..), checksum, played, settled)
import qualified Daggerhask.Rollback as Rollback
import Daggerhask.Sound (Cue (..), Sound (..))
import Daggerhask.Sprites (SwingDir (..))
import qualified Daggerhask.Stun as Stun

meetingTests :: World -> [(String, Bool)]
meetingTests world =
  [ ("messages: arrive as they were sent", and [ unpack (pack m) == Just m | m <- samples ])
  , ("messages: the longest still fits into a datagram", B.length (pack longest) <= largest && unpack (pack longest) == Just longest)
  , ("messages: with anything missing or added are thrown away", and [ isNothing (unpack (B.take n b)) | m <- samples, let b = pack m, n <- [0 .. B.length b - 1] ] && and [ isNothing (unpack (pack m <> B.singleton 0)) | m <- samples ])
  , ("messages: with a bit wrong do no harm", and [ maybe True sane (unpack (flipped i b)) | m <- samples, let b = pack m, i <- [0 .. 8 * B.length b - 1] ])
  , ("messages: numbers that are none are refused", all (isNothing . unpack . pack . News 1 1 . single) [noInput { inTurn = 0 / 0 }, noInput { inLook = 1 / 0 }, noInput { inForward = 1.5 }, noInput { inPick = Just (0 / 0, 0) }])
  , ("addresses: with and without a port", map address ["10.0.0.2", "friend.example:4000", "", ":4000", "a:b", "a:0", "a:70000"] == [Just ("10.0.0.2", usualPort), Just ("friend.example", 4000), Nothing, Nothing, Nothing, Nothing, Nothing])
  , ("setting out: both start in the same game, side by side", let g = setOut world 11 in party g == [0, 1] && checksum g == checksum (seenBy 1 g) && gap (playerAt (gPlayer g)) (playerAt (gPlayer (seenBy 1 g))) < 1.5 && all ((== Playing) . gScreen . flip seenBy g) [0, 1])
  , ("seeing: a friend who turns or stops does not jump, however late that is known", and [ smooth lag | lag <- [2, 5, 9] ])
  , ("seeing: nothing moves while the friend cannot be reached", still)
  , ("seeing: whoever waits for the other to catch up is not seen to go back", forwards)
  , ("hearing: a friend swings once for each swing, at any lag", and [ count Swing (heardBy 0 (talk lag 240 (swinger 1))) == swings | lag <- [0, 4, 9] ])
  , ("hearing: nor is anything of one's own heard twice", and [ count Swing (heardBy 0 (talk lag 240 (both (swinger 0) (wanderer 1)))) == swings && count CastSight (heardBy 0 (talk lag 120 (both seer fidget))) == 1 | lag <- [0, 4, 9] ])
  , ("hearing: a spell is cast once, even if a menu then stops the game at once", count CastSight (paused 30) == 1)
  , ("messages: a friend who has not heard anything for long is still not sent too much", let ls = deaf 80 in maximum (map (length . pkInputs . news) ls) > 30 && all ((<= largest) . B.length . pack . News maxBound maxBound' . news) ls)
  , ("hearing: a friend's steps, about as many as there are", and [ abs (count StepDirt (heardBy 1 (talk lag 240 (walker 0))) - count StepDirt (heardBy 0 (talk lag 240 (walker 0)))) <= 1 && count StepDirt (heardBy 1 (talk lag 240 (walker 0))) > 4 | lag <- [0, 4, 9] ])
  , ("hearing: a friend far off is not heard", count Swing (heardBy 0 (from distant 4 240 (swinger 1))) == 0)
  , ("leaving: whoever stays has the game to themselves", let (w, g, _) = alone (fst (last' (talk 4 100 (wanderer 1)))); h = step w stepTime noInput g in party g == [0] && party h == [0])
  ]
  where
    samples = [Hello 1 maxBound True 7, Knock 5, Welcome 2 3 False, Unlike 9, Bye 77, Got 4 9 IS.empty, Got 4 9 (IS.fromList [0, 1, 7, 8, 20]), Part 3 8 Mending 3 2 "some of it", Part 3 8 Joining 1 0 "", News 5 1 (Packet 0 [] 0 0 0 []), News 5 2 (Packet 12 (map odd' [0 .. 20]) 9 33 (-2.5) [(60, 1), (120, maxBound)]), News 6 3 (single every)]
    single i = Packet 0 [i] 0 0 0 []
    every = Input (-1) 1 0.3 (-0.2) True True True True True True True True (Just SwingRight) True True True True True True (Just 9) True (Just (-1, 1))
    maxBound' = 2 ^ (31 :: Int) - 1
    longest = News maxBound maxBound' fullest
    fullest = Packet 100000 (replicate 38 every) 100000 100000 30 [ (60 * i, maxBound) | i <- [1 .. 4] ]
    odd' n = noInput { inForward = fromIntegral (n `mod` 3) - 1, inTurn = hash 5 n 0 - 0.5, inUse = n `mod` 5 == 0, inSwing = if n `mod` 7 == 0 then Just SwingUp else Nothing, inChoice = if n `mod` 6 == 0 then Just n else Nothing, inGuard = n > 10 }
    flipped i b = let (a, c) = B.splitAt (i `div` 8) b in case B.uncons c of Just (x, d) -> a <> B.cons (complementBit x (i `mod` 8)) d; Nothing -> b
    sane m = case m of News _ _ p -> length (pkInputs p) < 256 && all (\i -> abs (inTurn i) <= 1000 && abs (inForward i) <= 1) (pkInputs p); _ -> True

    gap (a, b, c) (x, y, z) = sqrt ((a - x) ^ (2 :: Int) + (b - y) ^ (2 :: Int) + (c - z) ^ (2 :: Int))
    count s = length . filter ((== s) . cuSound)
    last' xs = case reverse xs of (a, _) : _ -> a; [] -> error "meeting: nothing there"

    start = quiet (setOut world 11)
    quiet g = g { gMobs = M.empty }
    distant = seenBy 0 ((\g -> g { gPlayer = (gPlayer g) { plX = plX (gPlayer g) + 80 } }) (seenBy 1 start))
    talk = from start

    -- Two who play sixty frames a second, so many frames apart: how things are
    -- after each, and what each heard in it.
    from g lag n act = go n ((begin, linkUp 0 world g), (begin, linkUp 1 world g)) (replicate lag [], replicate lag [])
      where
        go 0 _ _ = []
        go k ((pa, a), (pb, b)) (toA, toB) = ((a', b'), (heardA, heardB)) : go (k - 1 :: Int) ((pa', a'), (pb', b')) (drop 1 toA ++ [[news b']], drop 1 toB ++ [[news a']])
          where
            (heardA, pa', a') = side 0 (concat (take 1 toA)) pa a
            (heardB, pb', b') = side 1 (concat (take 1 toB)) pb b
            side who ps p l = let (due, p') = pace (1 / 60) (0, 0) (act who (played (peer l))) p; (cs, rest, l') = frame (1 / 60) ps due l in (cs, putBack rest p', l')
    heardBy who = concatMap ((if who == (0 :: Int) then fst else snd) . snd)

    both f g who n = if who == (0 :: Int) then f who n else g who n
    swinger me who n = if who == (me :: Int) && n `mod` 60 == 20 && n < 240 then noInput { inSwing = Just SwingLeft } else noInput
    swings = 4
    seer who n = if who == (0 :: Int) then noInput { inSpell = n `elem` [5, 10], inCast = n == 30 } else noInput
    -- Never the same for two steps, so that every packet puts something right.
    fidget _ n = noInput { inForward = if even n then 1 else -1 }
    walker me who _ = if who == (me :: Int) then noInput { inForward = 1 } else noInput
    -- Off one way, then another, with stops.
    wanderer me who n = if who == (me :: Int) then noInput { inForward = [1, 0, -1, 1, 0] !! (n `div` 25 `mod` 5), inStrafe = [0, 1, 1, -1, 0] !! (n `div` 25 `mod` 5) } else noInput

    -- What is heard of a spell and of a menu opened straight away, and for so long after.
    paused n = concat (zipWith (cuesBetween world) gs (drop 1 gs))
      where
        lone = let (_, g, _) = alone (linkUp 0 world start) in g
        gs = scanl (flip (step world stepTime)) lone ([noInput { inSpell = True }, noInput, noInput { inSpell = True }, noInput { inCast = True }, noInput { inSheet = True }] ++ replicate n noInput)

    -- Someone who does everything at once, and whose friend never hears of it.
    deaf n = go (n :: Int) (linkUp 0 world start) (linkUp 1 world start)
      where go 0 _ _ = []
            go k a b = let { (_, _, b') = frame (1 / 60) [] [noInput] b; (_, _, a') = frame (1 / 60) [news b'] [every { inSheet = False, inMap = False, inBack = False, inInventory = False, inTravel = False }] a } in a' : go (k - 1) a' b'

    -- Where someone sees the friend, frame by frame.
    seen l = playerAt (gPlayer (seenBy 1 (view begin l)))
    smooth lag = maximum jumps < 0.2 && maximum raw > 0.2
      where
        ls = map (fst . fst) (talk lag 300 (wanderer 1))
        jumps = zipWith gap (map seen ls) (drop 1 (map seen ls))
        spots = [ playerAt (gPlayer (seenBy 1 (snd (now l)))) | l <- ls ]
        raw = if lag < 5 then [1] else zipWith gap spots (drop 1 spots)

    still = stuck l && all (\k -> let g = view (snd (pace (k / 240) (1, 0) noInput { inTurn = 0.3 } begin)) l in playerAt (gPlayer g) == playerAt (gPlayer (snd (now l))) && plYaw (gPlayer g) == plYaw (gPlayer (snd (now l)))) [0 .. 3]
      where l = iterate (\m -> let (_, _, m') = frame (1 / 60) [] [noInput { inForward = 1 }] m in m') (linkUp 0 world start) !! 60

    -- One whose friend started late, walking.
    forwards = and (zipWith (\a b -> b >= a - 1e-4) along (drop 1 along)) && any id waited
      where
        (along, waited) = unzip (go (200 :: Int) (begin, linkUp 0 world start) (linkUp 1 world start) [])
        go 0 _ _ _ = []
        go k (p, a) b mail = (plZ' (view p' a'), not (null rest)) : go (k - 1) (putBack rest p', a') b' [news b']
          where
            (due, p') = pace (1 / 61) (0, 0) noInput { inForward = 1 } p
            (_, rest, a') = frame (1 / 61) mail due a
            (_, _, b') = if k > 180 then ([], [], b) else frame (1 / 60) [news a'] [noInput] b
        plZ' g = let q = gPlayer g; s = gPlayer start in (plX q - plX s) * sin (plYaw s) + (plZ q - plZ s) * cos (plYaw s)

meetingChecks :: World -> [(String, IO Bool)]
meetingChecks world =
  [ ("lines: two find each other, talk and hang up", pair $ \a b -> do
      -- The host knows that somebody is there only once they have begun.
      (ra0, rb) <- until' (met . snd) a b
      tell b p2
      ra <- (ra0 ++) <$> waitFor a (Heard p2 `elem`)
      tell a p1
      rb' <- waitFor b (Heard p1 `elem`)
      close a
      rest <- waitFor b (HungUp `elem`)
      pure (Met True `elem` ra && Met False `elem` rb && Heard p2 `elem` ra && Heard p1 `elem` rb' && HungUp `elem` rest))
  , ("lines: a game is handed over, and the talk goes on from there", pair $ \a b -> do
      (ra, _) <- until' (met . fst) a b
      let game = B.replicate 20000 65
      hand a Reloading game
      busy <- handing a
      (_, rb) <- until' (\(_, y) -> Given Reloading game `elem` y) a b
      _ <- settle a b
      done <- handing a
      tell b p2
      heard <- waitFor a (Heard p2 `elem`)
      pure (Met True `elem` ra && busy && Given Reloading game `elem` rb && not done && Heard p2 `elem` heard))
  , ("lines: a different version is turned away, and told so", hosted $ \host port -> stranger $ \s -> do
      m <- ask host s port (Hello (version + 1) 5 False 0)
      quiet <- listen host
      m2 <- ask host s port (Hello version 6 False 0)
      pure (m == Just (Unlike 5) && null quiet && welcomes 6 m2))
  , ("lines: a lost answer is asked for again, also once the game goes on", hosted $ \host port -> stranger $ \s -> do
      w1 <- ask host s port (Hello version 5 False 0)
      w2 <- ask host s port (Hello version 5 False 0)
      case w1 of
        Just (Welcome 5 key False) -> do
          post s port (News key 0 p1)
          got <- waitFor host (Heard p1 `elem`)
          w3 <- ask host s port (Hello version 5 False 0)
          pure (w1 == w2 && w1 == w3 && Met True `elem` got)
        _ -> pure False)
  , ("lines: nobody else can break in, or do harm with noise", hosted $ \host port -> stranger $ \s -> stranger $ \t -> do
      w <- ask host s port (Hello version 5 False 0)
      case w of
        Just (Welcome 5 key False) -> do
          post s port (News key 0 p1)
          _ <- waitFor host (Heard p1 `elem`)
          post t port (Bye (key + 1)) >> post t port (News (key + 2) 0 p2) >> post t port (Part (key + 2) 9 Reloading 1 0 "a game") >> post s port (News (key + 1) 0 p2) >> post s port (Bye (key + 1))
          mapM_ (\n -> sendTo t (B.pack [ floor (256 * hash n i 0) | i <- [0 .. n * 7] ]) (at port)) [0 .. 200]
          nobodyElse <- ask' t host port (Hello version 8 False 0)
          post s port (News key 0 p1)
          got <- waitFor host (Heard p1 `elem`)
          pure (isNothing nobodyElse && got == [Heard p1])
        _ -> pure False)
  , ("lines: a port that is taken, or a name that nobody has, is told plainly", hosted $ \_ port -> do
      again <- open (Host port)
      nobody' <- open (Join "no such machine" 1)
      pure (all (either (const True) (const False)) [again, nobody']))
  , ("lines: two find each other by swapping codes, with a server's help", served $ \server -> online' server True $ \a -> online' server False $ \b -> do
      ca <- coded a; cb <- coded b
      own <- befriend a ca
      junk <- befriend a "hello"
      ok <- mapM (uncurry befriend) [(a, cb), (b, ca)]
      (_, rb) <- until' (met . snd) a b
      tell b p2
      ra <- waitFor a (Heard p2 `elem`)
      pure (isJust own && isJust junk && ok == [Nothing, Nothing] && Met False `elem` rb && Heard p2 `elem` ra))
  , ("lines: closing one takes no time, and frees the port", hosted $ \host port -> do
      threadDelay 20000
      done <- timeout 500000 (close host)
      again <- open (Host port)
      either (const (pure ())) close again
      pure (isJust done && either (const False) (const True) again))
  , ("lines: a whole game is played over one", pair $ \a b -> do
      _ <- until' (met . snd) a b
      (la, lb) <- foldM (\(x, y) n -> threadDelay 1500 >> ((,) <$> turn a 0 n x <*> turn b 1 n y)) (linkUp 0 world start, linkUp 1 world start) [0 .. 500 :: Int]
      let (n, g) = settled (peer la); (m, h) = settled (peer lb)
      pure (played (peer la) > 400 && played (peer lb) > 400 && n > 300 && m > 300 && not (apart la) && not (apart lb) && (n /= m || checksum g == checksum h) && isJust (Rollback.partedAt (peer la)) == False))
  ]
  where
    start = setOut world 11
    turn line who n l = do
      rs <- listen line
      let i = noInput { inForward = if hash who (n `div` 20) 0 < 0.7 then 1 else -1, inTurn = 0.02, inSwing = if hash who n 1 < 0.03 then Just SwingUp else Nothing }
          (_, _, l') = frame (1 / 60) [ p | Heard p <- rs ] [i] l
      l' <$ tell line (news l')
    p1 = Packet 0 [noInput { inJump = True }] 0 1 0 []
    p2 = Packet 0 [noInput { inUse = True }, noInput] 1 2 0.5 []
    met rs = or [ True | Met _ <- rs ]
    welcomes n m = case m of Just (Welcome n' _ False) -> n == n'; _ -> False

    -- A STUN server on this machine.
    served act = stranger $ \s -> do
      let serving = recvFrom s 2048 >>= \(bytes, from) -> sequence_ [ sendTo s (Stun.encode (Stun.Answer i from)) from | Just (Stun.Ask i) <- [Stun.decode bytes] ] >> serving
      bracket (forkIO serving) killThread (\_ -> N.socketPort s >>= act . (,) "127.0.0.1" . fromIntegral)
    online' server hosts' = bracket (open (Online hosts' [server]) >>= either fail pure) close
    coded l = go (1000 :: Int) where go n = listen l >> code l >>= \c -> case c of { Just (c', _) -> pure (written c'); _ | n == 0 -> pure ""; _ -> threadDelay 5000 >> go (n - 1) }

    pair act = hosted $ \a port -> bracket (open (Join "127.0.0.1" port) >>= either fail pure) close (act a)
    -- Not where another run of these tests may be calling at the same time.
    hosted act = bracket (getMonotonicTimeNSec >>= \t -> let p = 30000 + fromIntegral (t `div` 1000 `mod` 18000) in free [p, p + 37 .. p + 700]) (close . fst) (uncurry act)
    free ports = case ports of
      [] -> fail "no port is free"
      p : ps -> open (Host p) >>= either (const (free ps)) (\l -> pure (l, p))

    -- Listen to both until something has come, for two seconds at most.
    until' done a b = go (400 :: Int) ([], [])
      where go n (x, y) | n == 0 || done (x, y) = pure (x, y)
                        | otherwise = do { x' <- listen a; y' <- listen b; threadDelay 5000; go (n - 1) (x ++ x', y ++ y') }
    settle a b = mapM_ (\_ -> listen a >> listen b >> threadDelay 5000) [0 .. 60 :: Int]
    waitFor l done = go (400 :: Int) []
      where go n x | n == 0 || done x = pure x
                   | otherwise = listen l >>= \x' -> threadDelay 5000 >> go (n - 1) (x ++ x')

    stranger = bracket (socket AF_INET Datagram defaultProtocol >>= \s -> s <$ bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))) N.close
    at port = SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1))
    post s port m = () <$ sendTo s (pack m) (at port)
    ask host s port m = post s port m >> answered 100 host s
    ask' s host port m = post s port m >> answered 20 host s
    answered n host s
      | n == (0 :: Int) = pure Nothing
      | otherwise = listen host >> timeout 5000 (recvFrom s 2048) >>= maybe (answered (n - 1) host s) (\(bytes, _) -> case unpack bytes of Just (Got _ _ _) -> answered (n - 1) host s; m -> pure m)
