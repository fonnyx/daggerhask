{-# LANGUAGE OverloadedStrings #-}
-- | SDL front end: window, input, saves, and a headless screenshot mode.
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (IOException, evaluate, finally, try)
import Control.Monad (foldM, forM, forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import Data.Bits (shiftL, shiftR, (.|.))
import Data.IORef
import Data.List (nub)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Vector.Storable.Mutable as SM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Ptr (castPtr, nullPtr)
import Foreign.Storable (pokeElemOff)
import SDL (($=))
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
import qualified SDL
import qualified SDL.Raw as Raw
import System.Directory (XdgDirectory (XdgData), createDirectoryIfMissing, getXdgDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Text.Read (readMaybe)

import Daggerhask.Cues
import Daggerhask.Game
import Daggerhask.Hud
import Daggerhask.Line (Line)
import qualified Daggerhask.Line as Line
import Daggerhask.Bond (Amiss (..), Report (..), patience)
import Daggerhask.Code (written)
import Daggerhask.Linked (Linked)
import qualified Daggerhask.Linked as Linked
import Daggerhask.Pace (Pace, begin, glimpse, pace, putBack, stepTime)
import Daggerhask.Message (Reason (..))
import Daggerhask.Palette
import Daggerhask.Raster
import Daggerhask.Render
import Daggerhask.Rollback (Packet (..), played, settled)
import Daggerhask.Save
import Daggerhask.Music
import Daggerhask.Sound (Cue, Reel (..), isBed, wave)
import Daggerhask.Stun (Outside (..))
import Daggerhask.World (Level (..))
import Audio
import qualified Scenes

defaultSeed :: Int
defaultSeed = 11

main :: IO ()
main = do
  given <- getArgs
  -- With a friend, but without a window; see 'headless'.
  let hidden = "--headless" `elem` given
      args = filter (/= "--headless") given
      meet seed role = if hidden then headless seed role else play seed (Just role)
  case args of
    r : _ | hidden, r `notElem` ["--online", "--host", "--join"] -> usage
    [] | not hidden -> play defaultSeed Nothing
    ["--seed", s] | Just n <- readMaybe s -> play n Nothing
    "--online" : role : more | role `elem` ["host", "join"], Just (seed, servers) <- online (role == "host") more -> meet seed (Line.Online (role == "host") (if null servers then Line.usualServers else servers))
    "--host" : more | Just (port, seed) <- hosting more -> meet seed (Line.Host port)
    ["--join", at] | Just (host, port) <- Line.address at -> meet defaultSeed (Line.Join host port)
    "--screenshots" : dir : names -> screenshots dir names
    ["--bench"] -> bench
    ["--sounds", dir] -> do
      createDirectoryIfMissing True dir
      forM_ [minBound .. maxBound] $ \s -> B.writeFile (dir </> (show s ++ ".wav")) (wav (wave s))
    "--music" : dir : names -> do
      createDirectoryIfMissing True dir
      forM_ [ p | p <- pieces, null names || pieceName p `elem` names ] $ \p -> do
        let r = reel p
        B.writeFile (dir </> (pieceName p ++ ".wav")) (wavStereo (rlTune r))
        unless (U.null (rlFight r)) $ B.writeFile (dir </> (pieceName p ++ "-Fight.wav")) (wavStereo (rlFight r))
    _ -> usage
  where
    usage = die "usage: daggerhask [--seed N | --host [PORT] [--seed N] | --join ADDRESS[:PORT] | --online host [--seed N] [--stun HOST:PORT]... | --online join [--stun HOST:PORT]... | --screenshots DIR [SCENE...] | --bench | --sounds DIR | --music DIR [PIECE...]]\nWith --host, --join or --online, --headless tests the connection without a window."
    -- A seed, and any STUN servers to ask instead of the usual ones.
    online hosts more = case more of
      [] -> Just (defaultSeed, [])
      "--seed" : s : rest | hosts, Just n <- readMaybe s -> (\(_, vs) -> (n, vs)) <$> online hosts rest
      "--stun" : at : rest | Just (host, port) <- Line.address at -> (\(n, vs) -> (n, (host, if ':' `elem` at then port else 3478) : vs)) <$> online hosts rest
      _ -> Nothing
    hosting more = case more of
      "--seed" : s : rest | Just n <- readMaybe s -> (\p -> (p, n)) <$> onPort rest
      _ | (rest, ["--seed", s]) <- splitAt (length more - 2) more, Just n <- readMaybe s -> (\p -> (p, n)) <$> onPort rest
        | otherwise -> (\p -> (p, defaultSeed)) <$> onPort more
    onPort ps = case ps of
      [] -> Just Line.usualPort
      [p] | Just n <- readMaybe p, n > 0, n < 65536 -> Just n
      _ -> Nothing

warmUp :: Assets -> IO ()
warmUp assets = do
  n <- getNumCapabilities
  let jobs = preload assets ++ [ mapM_ (\s -> wave s `seq` pure ()) ss | ss <- [filter (not . isBed) [minBound .. maxBound]] ]
          ++ [ wave s `seq` pure () | s <- [minBound .. maxBound], isBed s ]
      share k = [ j | (i, j) <- zip [0 ..] jobs, i `mod` n == k ]
  dones <- forM [0 .. n - 1] $ \k -> do
    done <- newEmptyMVar
    _ <- forkIO (sequence_ (share k) `finally` putMVar done ())
    pure done
  mapM_ takeMVar dones

-- Headless screenshots --------------------------------------------------------

screenshots :: FilePath -> [String] -> IO ()
screenshots dir names = do
  let assets = loadAssets
      world = buildWorld defaultSeed
      wanted = [ s | s@(n, _) <- Scenes.scenes world defaultSeed, null names || n `elem` names ]
  createDirectoryIfMissing True dir
  warmUp assets
  fr <- newFrame
  forM_ wanted $ \(name, g) -> do
    let w = worldFor world g
    renderView assets w fr 0.3 g
    drawHud w fr g
    pixels <- toRGBA fr (gHurt g) (blinkFlash g)
    B.writeFile (dir </> (name ++ ".bmp")) (bmp pixels)

-- | Time simulating and drawing each scene, turning a full circle.
bench :: IO ()
bench = do
  let assets = loadAssets
      world = buildWorld defaultSeed
      frames = 120 :: Int
      go _ _ _ 0 = pure ()
      go w fr g n = do
        let g' = step w 0.016 noInput { inTurn = 2 * pi / fromIntegral frames } g
        renderView assets w fr 0 g'
        drawHud w fr g'
        _ <- toRGBA fr 0 0
        go w fr g' (n - 1)
  warmUp assets
  fr <- newFrame
  forM_ (Scenes.scenes world defaultSeed) $ \(name, g) -> do
    let w = worldFor world g
    go w fr g (2 :: Int)
    t0 <- getMonotonicTime
    go w fr g frames
    t1 <- getMonotonicTime
    putStrLn (name ++ ": " ++ showFFloat (Just 2) ((t1 - t0) * 1000 / fromIntegral frames) " ms/frame")

-- | A 32-bit top-down BMP.
bmp :: B.ByteString -> B.ByteString
bmp pixels = B.concat [ "BM", le32 (54 + B.length pixels), le32 0, le32 54, le32 40, le32 screenW, le32 (-screenH)
                      , B.pack [1, 0, 32, 0], le32 0, le32 (B.length pixels), le32 2835, le32 2835, le32 0, le32 0, pixels ]
  where
    le32 :: Int -> B.ByteString
    le32 n = B.pack [ fromIntegral (n `shiftR` s) | s <- [0, 8, 16, 24] ]

-- | Look the framebuffer up in the palette, reddened when the player is hurt
-- and violet just after a blink.
toRGBA :: Frame -> Float -> Float -> IO B.ByteString
toRGBA fr hurt blink = BI.create (screenW * screenH * 4) $ \ptr -> do
  let table = U.map pack paletteRGB
      pack (r, g, b) = opaque .|. (mix r 220 150 `shiftL` 16) .|. (mix g 0 90 `shiftL` 8) .|. mix b 0 235
      opaque = 0xFF000000 :: Word32
      mix c red violet = round (towards violet (blink * 0.3) (towards red (min 0.4 (hurt * 0.7)) (fromIntegral c))) :: Word32
      towards t k c = c + (t - c) * k :: Float
  forM_ [0 .. screenW * screenH - 1] $ \i -> do
    c <- SM.unsafeRead (fColor fr) i
    pokeElemOff (castPtr ptr) i (U.unsafeIndex table (fromIntegral (c :: Word8)))

-- Saves -----------------------------------------------------------------------

-- | A game that has a friend in it is kept apart from those played alone.
savePath :: Bool -> IO FilePath
savePath shared = (</> (if shared then "together" else "quicksave")) <$> getXdgDirectory XdgData "daggerhask"

-- | The last game saved with a friend, or else the last one alone.
lastSaved :: Bool -> IO Loaded
lastSaved shared = savePath shared >>= loadFrom >>= \r -> if shared && r == Missing then lastSaved False else pure r

-- Interactive play --------------------------------------------------------------

data Session = Session
  { ssWorld :: World
  , ssGame, ssBefore :: Game  -- ^ now, and one step earlier
  , ssPace :: Pace, ssDrag :: Drag, ssVolume :: Int
  , ssLine :: Maybe Line
  -- | What is played with a friend. Their game must stay the same as this one,
  -- so then nothing but input may change it.
  , ssLinked :: Maybe Linked
  , ssAway :: Maybe Member            -- ^ a friend who has left, as they were
  , ssCalling :: Maybe String         -- ^ for whoever joins and has no game yet, what there is to say meanwhile
  , ssTold :: Maybe (Double, String)  -- ^ seconds to go on showing something that is no part of the game
  , ssMended :: Double                -- ^ seconds since the two games last had to be made the same
  , ssSwap :: Maybe Swap              -- ^ for finding the friend by swapping codes
  }

-- | What was said about that so far, so as to say it in the terminal just once.
data Swap = Swap
  { swTyped :: IO [String]        -- ^ lines from the terminal since the last time
  , swHow :: String               -- ^ how to enter the friend's code
  , swCode :: Maybe String        -- ^ this player's own
  , swAmiss :: [Amiss] }

-- | Start from some game.
opened :: World -> Game -> Int -> Session
opened w g volume = Session { ssWorld = w, ssGame = g, ssBefore = g, ssPace = begin, ssDrag = noDrag, ssVolume = volume
  , ssLine = Nothing, ssLinked = Nothing, ssAway = Nothing, ssCalling = Nothing, ssTold = Nothing, ssMended = 0, ssSwap = Nothing }

-- | Go on from another game in the same session, alone.
turnedTo :: World -> Game -> Session -> Session
turnedTo w g s = (opened w g (ssVolume s)) { ssLine = ssLine s, ssAway = ssAway s, ssSwap = ssSwap s }

-- | Go on from a game that both have, as whoever sees it like this.
linkedIn :: World -> Game -> Session -> Session
linkedIn w g s = (turnedTo w g s) { ssLinked = Just (Linked.linkUp (gSelf g) w g), ssAway = Nothing }

play :: Int -> Maybe Line.Role -> IO ()
play seed role = do
  -- Before there is a window, so that whatever is wrong can be read at once.
  line <- maybe (pure Nothing) (fmap Just . (either die pure =<<) . Line.open) role
  swapping <- if maybe False Line.online line then Just <$> terminal "Paste your friend's code here, or copy it and press V in the game." else pure Nothing
  SDL.initialize [SDL.InitVideo]
  window <- SDL.createWindow "Daggerhask" SDL.defaultWindow { SDL.windowInitialSize = SDL.V2 1280 960, SDL.windowResizable = True }
  renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer { SDL.rendererType = SDL.AcceleratedVSyncRenderer }
  target <- SDL.createTexture renderer SDL.ARGB8888 SDL.TextureAccessStreaming (SDL.V2 (fromIntegral screenW) (fromIntegral screenH))
  -- SDL starts in text input mode, where macOS offers accents for held keys.
  SDL.stopTextInput
  let assets = loadAssets
      world0 = buildWorld seed
  warmUp assets
  audio <- openAudio
  fr <- newFrame
  session <- newIORef (meeting role line swapping (opened world0 (newGame world0 seed) 7))
  worn <- newIORef []
  conductor <- newIORef newConductor
  -- SDL.time counts from boot, so it must stay a Double: after days of uptime
  -- a Float can no longer resolve the length of a frame.
  start <- SDL.time :: IO Double
  let loop prev = do
        events <- map SDL.eventPayload <$> SDL.pollEvents
        now <- SDL.time
        let pressed = mapMaybe keyDown events
        (quit, cues) <- update session (now - prev) events pressed
        s <- readIORef session
        let heard = ssGame s
            (tune, fight) = musicLevel heard
        modifyIORef' conductor (conduct (realToFrac (now - prev)) (musicFor (ssWorld s) heard) (embattled (ssWorld s) heard))
        c <- readIORef conductor
        forM_ audio $ \a -> feed a ((fromIntegral (ssVolume s) / 10) ^ (2 :: Int) * 1.6) (bedLevel heard) (cnPiece c, tune, if cnHeat c > 0 then fight else 0) cues
        lost <- outOfReach s
        let g = pictured s
        before <- readIORef worn
        when (garb g /= before) $ writeIORef worn (garb g) >> void (forkIO (dress assets (garb g)))
        _ <- SDL.setMouseLocationMode (if gScreen g == Playing then SDL.RelativeLocation else SDL.AbsoluteLocation)
        renderView assets (ssWorld s) fr (realToFrac (now - start)) g
        maybe (drawHud (ssWorld s) fr g) (drawWaiting fr g) (ssCalling s)
        when (lost > 0.7) $ drawNotice fr ("Waiting for your friend..." : [ l | lost > givenUp, l <- "[Enter] Go on alone     [Esc] Quit" : [ swapKeys | isJust (ssSwap s) ] ])
        pixels <- toRGBA fr (gHurt g) (blinkFlash g)
        _ <- SDL.updateTexture target Nothing pixels (fromIntegral (screenW * 4))
        size <- SDL.get (SDL.windowSize window)
        out <- SDL.get (SDL.rendererViewport renderer)
        let SDL.V2 w h = maybe size (\(SDL.Rectangle _ sz) -> sz) out
        SDL.rendererDrawColor renderer $= SDL.V4 0 0 0 255
        SDL.clear renderer
        SDL.copy renderer target Nothing (Just (letterbox w h))
        SDL.present renderer
        unless (quit || SDL.QuitEvent `elem` events) (loop now)
  loop start
  readIORef session >>= mapM_ Line.close . ssLine
  mapM_ closeAudio audio
  SDL.destroyWindow window
  SDL.quit
  where
    -- The largest centred 4:3 area, the shape 320x200 had on a monitor.
    letterbox w h =
      let w' = min w (h * 4 `div` 3); h' = min h (w * 3 `div` 4)
      in SDL.Rectangle (SDL.P (SDL.V2 ((w - w') `div` 2) ((h - h') `div` 2))) (SDL.V2 w' h')

-- | How to begin, for whoever is to meet a friend.
meeting :: Maybe Line.Role -> Maybe Line -> Maybe Swap -> Session -> Session
meeting role line swapping s = s
  { ssLine = line
  , ssSwap = swapping
  , ssCalling = case role of Just (Line.Join _ _) -> Just calling; Just (Line.Online False _) -> Just swapKeys; _ -> Nothing
  , ssTold = case role of Just (Line.Host port) -> Just (20, "Your friend can join you on port " ++ show port ++ "."); _ -> Nothing }

-- Testing a connection --------------------------------------------------------

-- | How a connection has done, for 'headless' to tell.
data Tally = Tally
  { taSince, taNext :: Double   -- ^ when the friend came, and when to tell something again
  , taPackets, taTrips :: Int   -- ^ packets since the last time, and steps that their answers took in all
  , taStep, taSame, taOther :: Int  -- ^ the last step at which the games were compared, and how often they were the same or not
  , taPlayed :: Int
  , taProven :: Bool }

-- | Play with a friend without a window, sound or keys, and say in the terminal
-- how the connection does. It is the real thing apart from that, so a machine
-- without a screen can stand in for a friend. The player walks round in a small
-- square, so that the friend can see it work.
headless :: Int -> Line.Role -> IO ()
headless seed role = do
  hSetBuffering stdout LineBuffering
  line <- either die pure =<< Line.open role
  swapping <- if Line.online line then Just <$> terminal "Paste your friend's code here." else pure Nothing
  let world = buildWorld seed
  session <- newIORef (meeting (Just role) (Just line) swapping (opened world (newGame world seed) 0))
  readIORef session >>= mapM_ (putStrLn . snd) . ssTold
  start <- getMonotonicTime
  latest <- newIORef (start, "")
  let loop prev tally = do
        threadDelay 4000
        now <- getMonotonicTime
        s0 <- readIORef session
        s1 <- swapped line [] s0
        (s2, ps) <- attend line s1 { ssTold = Nothing }
        writeIORef session s2 { ssMended = ssMended s2 + now - prev }
        when (ssCalling s2 == Nothing) $ void (playing session ps (now - prev) (walking (now - start), const False) [] [])
        s3 <- readIORef session
        -- What is amiss has been told by now, and at more length.
        forM_ (snd <$> ssTold s3) $ \t -> unless (t `elem` map (fst . amissText) [OldPass, BothHost, BothJoin, Unanswered, OneWay]) $ do
          -- Some of it comes again several times a second, for as long as it is so.
          (at, before) <- readIORef latest
          unless (t == before && now - at < 3) (putStrLn t)
          writeIORef latest (now, t)
        quiet <- Line.silence line
        reported now quiet (fmap snd (ssTold s3) == Just mended) ps (ssLinked s3) tally >>= loop now
  loop start Nothing `finally` Line.close line
  where
    walking t k = case floor t `mod` 4 :: Int of
      0 -> k == SDL.ScancodeW
      1 -> k == SDL.ScancodeD
      2 -> k == SDL.ScancodeS
      _ -> k == SDL.ScancodeA

-- | Take note of what has just arrived, and of whether the games had to be made the
-- same again, and tell every five seconds how it goes.
reported :: Double -> Double -> Bool -> [Packet] -> Maybe Linked -> Maybe Tally -> IO (Maybe Tally)
reported _ _ _ _ Nothing _ = pure Nothing
reported now quiet differed ps (Just l) before
  | now < taNext t = pure (Just t)
  | otherwise = do
      putStrLn ("  " ++ seconds (now - taSince t) ++ " s: " ++ if taPackets t == 0
        then "nothing heard for " ++ seconds quiet ++ " s"
        else show (taPackets t) ++ " packets in 5 s, there and back in " ++ (if trip < 17 then "under 17" else "about " ++ show trip) ++ " ms, games compared " ++ show (taSame t + taOther t) ++ " times, " ++ if taOther t == 0 then "always the same" else "but different " ++ show (taOther t) ++ (if taOther t == 1 then " time" else " times") ++ ", which should never happen")
      let proven = taSame t >= 5 && taOther t == 0 && taPackets t > 0
      when (proven && not (taProven t)) (putStrLn "The connection works. Press Ctrl-C to stop.")
      pure (Just t { taNext = now + 5, taPackets = 0, taTrips = 0, taProven = proven || taProven t })
  where
    steps = played (Linked.peer l)
    -- Counted in steps, so it cannot be told more exactly than one of them.
    trip = taTrips t * 1000 `div` (60 * taPackets t)
    -- Every time that one gives the other a game, both count from the start.
    fresh = Tally now (now + 5) 0 0 (-1) 0 0 steps False
    t0 = case before of
      Nothing -> fresh
      Just b | steps < taPlayed b -> b { taStep = -1 }
             | otherwise -> b
    compared = nub [ (n, a == b) | p <- ps, (n, a) <- pkSums p, (m, b) <- pkSums (Linked.news l), n == m, n > taStep t0 ]
    t = t0 { taPackets = taPackets t0 + length ps, taTrips = taTrips t0 + sum [ max 0 (steps - pkKnown p) | p <- ps ]
           , taStep = maximum (taStep t0 : map fst compared), taSame = taSame t0 + length (filter snd compared), taOther = taOther t0 + length (filter (not . snd) compared) + (if differed then 1 else 0), taPlayed = steps }
    seconds x = show (round x :: Int)

-- | The game as it is to be drawn.
pictured :: Session -> Game
pictured s = g { gLog = take 4 (maybe id (:) told (gLog g)) }
  where
    g = maybe (glimpse False (ssPace s) (ssBefore s) (ssGame s)) (Linked.view (ssPace s)) (ssLinked s)
    told = (\(t, msg) -> (realToFrac t, msg)) <$> ssTold s

-- | For how many seconds the friend has not been heard, if the game stands still.
outOfReach :: Session -> IO Double
outOfReach s = case (ssLine s, ssLinked s) of
  (Just line, Just l) -> Line.handing line >>= \busy -> if busy || Linked.stuck l then Line.silence line else pure 0
  _ -> pure 0

-- | After so many seconds of that, the player may do something about it.
givenUp :: Double
givenUp = 5

keyDown :: SDL.EventPayload -> Maybe SDL.Scancode
keyDown (SDL.KeyboardEvent e)
  | SDL.keyboardEventKeyMotion e == SDL.Pressed, not (SDL.keyboardEventRepeat e) = Just (SDL.keysymScancode (SDL.keyboardEventKeysym e))
keyDown _ = Nothing

-- | The world a game needs. A new crypt is built in the background, so that it
-- is ready by the time the player walks there.
moveTo :: World -> Game -> IO World
moveTo w g
  | wSpec w' == wSpec w = pure w
  | otherwise = w' <$ dug w'
  where w' = worldFor w g

-- | Get ready what can be seen first of a crypt.
dug :: World -> IO ()
dug w = void (forkIO (mapM_ evaluate (lvChunksNear (wCrypt w) 0 0 0)))

-- | Give the friend a game to go on from, and go on from it as well.
handOver :: Line -> Reason -> World -> Game -> Session -> IO Session
handOver line why w g s = do
  Line.hand line why (BC.pack (show g))
  (\w' -> linkedIn w' g s) <$> moveTo w g

-- | What whoever joins gets to see while nobody answers.
calling :: String
calling = "Calling your friend"

-- | How to swap codes without leaving the game.
swapKeys :: String
swapKeys = "[C] Copy your code   [V] Paste your friend's"

-- | Read the terminal in the background, in case the friend's code is pasted there.
terminal :: String -> IO Swap
terminal how = do
  hSetBuffering stdout LineBuffering
  typed <- newIORef []
  let reading = (try getLine :: IO (Either IOException String)) >>= either (const (pure ())) (\l -> atomicModifyIORef' typed (\ls -> (l : ls, ())) >> reading)
  _ <- forkIO reading
  putStrLn "Finding out how your friend can reach you..."
  pure (Swap (reverse <$> atomicModifyIORef' typed (\ls -> ([], ls))) how Nothing [])

-- | Swap codes with the friend, in the terminal or by the clipboard, and say what stands
-- in the way of meeting.
swapped :: Line -> [SDL.Scancode] -> Session -> IO Session
swapped line pressed s = case ssSwap s of
  Nothing -> pure s
  Just sw -> do
    own <- Line.code line
    alone' <- maybe (pure True) (const ((> patience) <$> Line.silence line)) (ssLinked s)
    typed <- filter (any (/= ' ')) <$> swTyped sw
    clip <- if alone' && SDL.ScancodeV `elem` pressed then (: []) <$> fromClipboard else pure []
    s1 <- case own of
      Just (c, seen) | Just (written c) /= swCode sw -> do
        putStrLn (unlines ([ "Your code has changed, so send it again." | isJust (swCode sw) ] ++ ["Your code, to send to your friend:", "", "  " ++ written c, ""] ++ about seen ++ [swHow sw]))
        pure (if not alone' then s else if isJust (swCode sw) then tell 60 "Your code has changed. [C] Copy it" s
          -- Whoever joins sees that all the time.
          else if isJust (ssCalling s) then s else tell 60 swapKeys s)
      _ -> pure s
    s2 <- foldM entered s1 (typed ++ clip)
    s3 <- case own of
      _ | not (alone' && SDL.ScancodeC `elem` pressed) -> pure s2
      Nothing -> pure (tell 4 "Your code is not ready yet." s2)
      Just (c, _) -> (\ok -> tell 6 (if ok then "Copied. Send it to your friend." else "It cannot be copied. See the terminal.") s2) <$> toClipboard (written c)
    wrong <- Line.trouble line
    -- Once is enough, and only if nothing plainer was found to be wrong.
    s4 <- case wrong of
      Just w | all (`elem` [Unanswered, OneWay]) (said s3), w `notElem` said s3 -> complain w s3
      _ -> pure s3
    pure s4 { ssSwap = (\w -> w { swCode = maybe (swCode w) (Just . written . fst) own }) <$> ssSwap s4 }
  where
    entered s' text = Line.befriend line text >>= \r -> case r of
      Just why -> tell 6 why s' <$ putStrLn why
      Nothing -> tell 6 "Looking for your friend..." s' { ssCalling = calling <$ ssCalling s', ssSwap = (\w -> w { swAmiss = [] }) <$> ssSwap s' } <$ putStrLn "Looking for your friend..."
    about seen = case seen of
      Steady -> []
      Varying -> ["Your router shows every address another port (a \"symmetric NAT\"), so this may not work.", "If it does not, try another network, such as a phone's.", ""]
      Unsure -> ["Only one STUN server has answered, so it is not certain that this code will work.", ""]
      Unseen -> ["No STUN server has answered, so this code only works within your own network.", ""]

said :: Session -> [Amiss]
said = maybe [] swAmiss . ssSwap

tell :: Double -> String -> Session -> Session
tell t msg s = s { ssTold = Just (t, msg) }

-- | Say what is wrong, and in the terminal how to put it right, but there only once.
complain :: Amiss -> Session -> IO Session
complain wrong s = do
  unless (wrong `elem` said s) (putStrLn (unlines (short : more)))
  pure (tell (if wrong `elem` [Unanswered, OneWay] then 20 else 4) short s) { ssSwap = (\w -> w { swAmiss = nub (wrong : swAmiss w) }) <$> ssSwap s }
  where (short, more) = amissText wrong

-- | In short, and what to do about it.
amissText :: Amiss -> (String, [String])
amissText wrong = case wrong of
  OldPass -> ("Your friend has an old code of yours.", ["There is a new one each time you start. Send them the one above."])
  BothHost -> ("You both host. One of you has to join.", ["One of you starts with --online host, and the other with --online join."])
  BothJoin -> ("You both join. One of you has to host.", ["One of you starts with --online host, and the other with --online join."])
  Unanswered -> ("No word from your friend yet.",
    [ "Still trying. If it stays like this:"
    , "- Your friend may not have pasted your code yet, or one of you has an old one."
    , "- One of your routers may give every address another port. If so, it says so below the code."
    , "- A firewall may block UDP on either side." ])
  OneWay -> ("Your friend is heard, but does not hear you.",
    [ "Still trying. If it stays like this:"
    , "- You may have an old code of your friend's."
    , "- A firewall or router on your friend's side may block what you send." ])

toClipboard :: String -> IO Bool
toClipboard text = (== 0) <$> BC.useAsCString (BC.pack text) Raw.setClipboardText

fromClipboard :: IO String
fromClipboard = Raw.getClipboardText >>= \p -> if p == nullPtr then pure "" else (BC.unpack <$> BC.packCString p) <* Raw.free (castPtr p)

-- | Take in what came over the line. Gives the packets that are still of use.
attend :: Line -> Session -> IO (Session, [Packet])
attend line s0 = do
  Line.begins line (gScreen (ssGame s0) /= Title)
  reports <- Line.listen line
  fmap reverse <$> foldM taken (s0, []) reports
  where
    say s msg = tell 4 msg s
    taken (s, ps) r = case r of
      Heard p -> pure (s, p : ps)
      -- Also when they had to start their program again, and are still in the game.
      Met True -> (\s' -> (say s' "Your friend is here.", [])) <$> handOver line Joining (ssWorld s) (if gScreen (ssGame s) == Title then Linked.setOut (ssWorld s) (gSeed (ssGame s)) else bringBack (ssAway s) (ssGame s)) s
      Met False -> pure (s { ssCalling = "Your friend is getting the game ready" <$ ssCalling s }, [])
      Given why bytes | Just g <- readSave (BC.unpack bytes), k : _ <- [ k | k <- party g, k /= gSelf g ] -> do
        let g' = seenBy k g
        w <- moveTo (ssWorld s) g'
        pure (say (linkedIn w g' s) (case why of
          Joining -> "Your friend is here."
          Reloading -> "Your friend has loaded a saved game."
          StartingOver -> "Your friend has started a new game."
          Mending -> mended), [])
      Given _ _ -> pure (say s "Your friend's game cannot be read.", ps)
      -- Whoever was called is gone, but whoever hosts can be called again.
      HungUp | Just l <- ssLinked s -> pure (say (parted l s) "Your friend has left.", [])
             | otherwise -> pure (s { ssCalling = calling <$ ssCalling s }, [])
      Refused why -> pure (if ssCalling s /= Nothing then s { ssCalling = "Press Esc to quit" <$ ssCalling s, ssTold = Just (3600, why) } else say s why, ps)
      Wrong wrong -> (\s' -> (s', ps)) <$> complain wrong s

mended :: String
mended = "The two games had come apart, and are the same again."

-- | Alone again, for now.
parted :: Linked -> Session -> Session
parted l s = (turnedTo w g s) { ssAway = away } where (w, g, away) = Linked.alone l

-- | Advance the session one frame. Returns whether to quit, and new sounds.
update :: IORef Session -> Double -> [SDL.EventPayload] -> [SDL.Scancode] -> IO (Bool, [Cue])
update ref dt events pressed = do
  s <- readIORef ref
  (s', ps) <- maybe (pure (s, [])) (\line -> swapped line pressed s >>= attend line) (ssLine s)
  writeIORef ref s' { ssTold = ssTold s' >>= \(t, msg) -> if t > dt then Just (t - dt, msg) else Nothing, ssMended = ssMended s' + dt }
  if ssCalling s' /= Nothing then pure (SDL.ScancodeEscape `elem` pressed, []) else do
    held <- SDL.getKeyboardState
    buttons <- SDL.getMouseButtons
    playing ref ps dt (held, buttons) events pressed

-- | With which keys and buttons are held down.
playing :: IORef Session -> [Packet] -> Double -> (SDL.Scancode -> Bool, SDL.MouseButton -> Bool) -> [SDL.EventPayload] -> [SDL.Scancode] -> IO (Bool, [Cue])
playing ref packets dt (held, buttons) events pressed = do
  s <- readIORef ref
  let g = ssGame s
      hit k = k `elem` pressed
      axis a b = (if held a then 1 else 0) - (if held b then 1 else 0)
      (mx, my) = foldr (\e (a, b) -> case e of
        SDL.MouseMotionEvent m | SDL.V2 x y <- SDL.mouseMotionEventRelMotion m -> (a + fromIntegral x, b + fromIntegral y)
        _ -> (a, b)) (0, 0) events :: (Float, Float)
      active = gScreen g == Playing
      left motion = or [ True | SDL.MouseButtonEvent e <- events, SDL.mouseButtonEventMotion e == motion, SDL.mouseButtonEventButton e == SDL.ButtonLeft ]
      randomStroke = toEnum (gRolls g `mod` 4)
      blocking = buttons SDL.ButtonRight
      (drag, stroke)
        | active = strokes (realToFrac dt) randomStroke (committed blocking g) (left SDL.Pressed, left SDL.Released, buttons SDL.ButtonLeft) (mx, my) (ssDrag s)
        | otherwise = (noDrag, Nothing)
      look = if steering drag then 0.0026 else 0
      input = Input
        { inForward = axis SDL.ScancodeW SDL.ScancodeS, inStrafe = axis SDL.ScancodeD SDL.ScancodeA
        , inTurn = mx * look, inLook = -my * look
        , inRun = held SDL.ScancodeLShift || held SDL.ScancodeRShift, inJump = hit SDL.ScancodeF, inBlink = hit SDL.ScancodeSpace, inBlinkHeld = held SDL.ScancodeSpace
        , inUse = hit SDL.ScancodeE, inCast = hit SDL.ScancodeQ, inDrink = hit SDL.ScancodeH, inSpell = hit SDL.ScancodeR
        , inSwing = fst <$> stroke, inAimed = maybe False snd stroke, inGuard = blocking
        , inSheet = hit SDL.ScancodeTab, inInventory = hit SDL.ScancodeI, inMap = hit SDL.ScancodeM, inBack = hit SDL.ScancodeEscape
        , inChoice = listToMaybe [ n | (k, n) <- zip [SDL.Scancode1, SDL.Scancode2, SDL.Scancode3, SDL.Scancode4, SDL.Scancode5, SDL.Scancode6, SDL.Scancode7, SDL.Scancode8, SDL.Scancode9] [1 ..], hit k ]
        , inTravel = hit SDL.ScancodeT
        , inPick = listToMaybe [ d | (ks, d) <- [([SDL.ScancodeW, SDL.ScancodeUp], (0, 1)), ([SDL.ScancodeS, SDL.ScancodeDown], (0, -1)), ([SDL.ScancodeD, SDL.ScancodeRight], (1, 0)), ([SDL.ScancodeA, SDL.ScancodeLeft], (-1, 0))], any hit ks ] }
      note msg h = h { gLog = take 4 ((3, msg) : filter ((/= msg) . snd) (gLog h)) }
      turning = (axis SDL.ScancodeRight SDL.ScancodeLeft * 2.2, axis SDL.ScancodeUp SDL.ScancodeDown * 1.4)
      (due, pace') = pace dt turning input (ssPace s)
      settle h = writeIORef ref s { ssVolume = volume, ssGame = h, ssBefore = h, ssPace = begin, ssDrag = drag }
      restart w0 h = moveTo w0 h >>= \w -> writeIORef ref (turnedTo w h s)
      volume = max 0 (min 10 (ssVolume s + (if hit SDL.ScancodeEquals then 1 else 0) - (if hit SDL.ScancodeMinus then 1 else 0)))
      -- One step, and what is heard of it.
      onward (w, _, h, cues) i = let h' = step w stepTime i h in (\w' -> (w', h, h', cues ++ cuesBetween w h h')) <$> moveTo w h'
      quiet = ([] <$)
      -- Played with a friend now, or kept for one.
      shared = isJust (ssLine s) || ssAway s /= Nothing
      saving = hit SDL.ScancodeF5 && gScreen g `elem` [Playing, Leaving]
      over = gScreen g == Slain && null (living g) && hit SDL.ScancodeReturn
      keep h = savePath shared >>= (`saveTo` keepable h) >>= \ok -> pure (if ok then "Game saved." else "The game could not be saved.")
      none = "There is no saved game to load."
      damaged = "The saved game is damaged, and cannot be loaded."
      told msg s' = s' { ssTold = Just (3, msg) }

      -- With a friend. Whatever is said must stay out of the game.
      together line l
        | hit SDL.ScancodeF9 = quiet $ lastSaved True >>= \r -> case r of
            Loaded h -> handOver line Reloading (ssWorld s) (bringBack friend h) s >>= writeIORef ref . told "Game loaded."
            Missing -> writeIORef ref (told none s)
            Damaged -> writeIORef ref (told damaged s)
        | over = quiet $ let w = buildWorld (gSeed g) in handOver line StartingOver w (seenBy (gSelf g) (Linked.setOut w (gSeed g))) s >>= writeIORef ref
        | otherwise = do
            lost <- outOfReach s
            busy <- Line.handing line
            hosts <- Line.hosts line
            msg <- if saving then Just <$> keep (snd (settled (Linked.peer l))) else pure (if volume /= ssVolume s then Just ("Volume " ++ show volume) else Nothing)
            -- Until the friend has the game that this one starts from, it waits.
            let (cues, unplayed, l') = if busy then ([], [], l) else Linked.frame dt packets due l
                (w, h) = Linked.now l'
                s' = maybe id told msg s { ssWorld = w, ssGame = h, ssVolume = volume, ssPace = if busy then begin else putBack unplayed pace', ssDrag = drag, ssLinked = Just l' }
            when (wSpec w /= wSpec (ssWorld s)) (dug w)
            unless (busy || null due) (Line.tell line (Linked.news l'))
            cues <$ if lost > givenUp && hit SDL.ScancodeReturn
              then do
                if hosts then Line.leave line else Line.close line
                writeIORef ref (told "You go on alone." (parted l' s') { ssLine = if hosts then Just line else Nothing })
              else if Linked.apart l' && hosts && not busy && ssMended s > 5
                then handOver line Mending w h s' >>= writeIORef ref . told mended
                else writeIORef ref s'
        where friend = fst (setAside g)
  lost <- outOfReach s
  cues <- case (ssLine s, ssLinked s) of
   (Just line, Just l) -> together line l
   _ -> if hit SDL.ScancodeF9
    then quiet $ lastSaved shared >>= \r -> case r of
      Loaded h | (away, h') <- setAside h -> restart (ssWorld s) (note "Game loaded." h') >> modifyIORef' ref (\s' -> s' { ssAway = away })
      Missing -> settle (note none g)
      Damaged -> settle (note damaged g)
    else if saving
      then quiet $ keep (if ssAway s == Nothing then g else bringBack (ssAway s) g) >>= \msg -> settle (note msg g)
      else if over
        then quiet $ let w = buildWorld (gSeed g) in restart w (newGame w (gSeed g))
        else do
          (w, before, after, cues) <- foldM onward (ssWorld s, ssBefore s, g, []) due
          let louder = if volume /= ssVolume s then note ("Volume " ++ show volume) else id
          cues <$ writeIORef ref s { ssWorld = w, ssVolume = volume, ssGame = louder after, ssBefore = before, ssPace = pace', ssDrag = drag }
  -- In the middle of a game Escape only asks; see 'Leaving'.
  pure (hit SDL.ScancodeEscape && (gScreen g `elem` [Title, Slain] || lost > givenUp) || hit SDL.ScancodeReturn && gScreen g == Leaving, cues)
