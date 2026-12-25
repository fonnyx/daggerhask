{-# LANGUAGE OverloadedStrings #-}
-- | SDL front end: window, input, saves, and a headless screenshot mode.
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate, finally)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Data.Bits (shiftL, shiftR, (.|.))
import Data.IORef
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Vector.Storable.Mutable as SM
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Ptr (castPtr)
import Foreign.Storable (pokeElemOff)
import SDL (($=))
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
import qualified SDL
import System.Directory (XdgDirectory (XdgData), createDirectoryIfMissing, getXdgDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import Text.Read (readMaybe)

import Daggerhask.Cues
import Daggerhask.Game
import Daggerhask.Hud
import Daggerhask.Palette
import Daggerhask.Raster
import Daggerhask.Render
import Daggerhask.Save
import Daggerhask.Music
import Daggerhask.Sound (Cue, Reel (..), isBed, wave)
import Daggerhask.World (Level (..))
import Audio
import qualified Scenes

defaultSeed :: Int
defaultSeed = 11

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> play defaultSeed
    ["--seed", s] | Just n <- readMaybe s -> play n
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
    _ -> die "usage: daggerhask [--seed N | --screenshots DIR [SCENE...] | --bench | --sounds DIR | --music DIR [PIECE...]]"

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

savePath :: IO FilePath
savePath = (</> "quicksave") <$> getXdgDirectory XdgData "daggerhask"

-- Interactive play --------------------------------------------------------------

data Session = Session { ssWorld :: World, ssGame :: Game, ssDrag :: Drag, ssVolume :: Int }

play :: Int -> IO ()
play seed = do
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
  session <- newIORef (Session world0 (newGame world0 seed) noDrag 7)
  conductor <- newIORef newConductor
  -- SDL.time counts from boot, so it must stay a Double: after days of uptime
  -- a Float can no longer resolve the length of a frame.
  start <- SDL.time :: IO Double
  let loop prev = do
        events <- map SDL.eventPayload <$> SDL.pollEvents
        now <- SDL.time
        let dt = realToFrac (min 0.05 (now - prev)) :: Float
            pressed = mapMaybe keyDown events
        (quit, cues) <- update session dt events pressed
        s <- readIORef session
        let g = ssGame s
            (tune, fight) = musicLevel g
        modifyIORef' conductor (conduct dt (musicFor (ssWorld s) g) (embattled (ssWorld s) g))
        c <- readIORef conductor
        forM_ audio $ \a -> feed a ((fromIntegral (ssVolume s) / 10) ^ (2 :: Int) * 1.6) (bedLevel g) (cnPiece c, tune, if cnHeat c > 0 then fight else 0) cues
        _ <- SDL.setMouseLocationMode (if gScreen g == Playing then SDL.RelativeLocation else SDL.AbsoluteLocation)
        renderView assets (ssWorld s) fr (realToFrac (now - start)) g
        drawHud (ssWorld s) fr g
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
  mapM_ closeAudio audio
  SDL.destroyWindow window
  SDL.quit
  where
    -- The largest centred 4:3 area, the shape 320x200 had on a monitor.
    letterbox w h =
      let w' = min w (h * 4 `div` 3); h' = min h (w * 3 `div` 4)
      in SDL.Rectangle (SDL.P (SDL.V2 ((w - w') `div` 2) ((h - h') `div` 2))) (SDL.V2 w' h')

keyDown :: SDL.EventPayload -> Maybe SDL.Scancode
keyDown (SDL.KeyboardEvent e)
  | SDL.keyboardEventKeyMotion e == SDL.Pressed, not (SDL.keyboardEventRepeat e) = Just (SDL.keysymScancode (SDL.keyboardEventKeysym e))
keyDown _ = Nothing

-- | The world a game needs. A new crypt is built in the background, so that it
-- is ready by the time the player walks there.
moveTo :: World -> Game -> IO World
moveTo w g
  | wSpec w' == wSpec w = pure w
  | otherwise = w' <$ forkIO (mapM_ evaluate (lvChunksNear (wCrypt w') 0 0 0))
  where w' = worldFor w g

-- | Advance the session one frame. Returns whether to quit, and new sounds.
update :: IORef Session -> Float -> [SDL.EventPayload] -> [SDL.Scancode] -> IO (Bool, [Cue])
update ref dt events pressed = do
  s <- readIORef ref
  held <- SDL.getKeyboardState
  buttons <- SDL.getMouseButtons
  let g = ssGame s
      hit k = k `elem` pressed
      axis a b = (if held a then 1 else 0) - (if held b then 1 else 0)
      (mx, my) = foldr (\e (a, b) -> case e of
        SDL.MouseMotionEvent m | SDL.V2 x y <- SDL.mouseMotionEventRelMotion m -> (a + fromIntegral x, b + fromIntegral y)
        _ -> (a, b)) (0, 0) events :: (Float, Float)
      playing = gScreen g == Playing
      left motion = or [ True | SDL.MouseButtonEvent e <- events, SDL.mouseButtonEventMotion e == motion, SDL.mouseButtonEventButton e == SDL.ButtonLeft ]
      randomStroke = toEnum (gRolls g `mod` 4)
      blocking = buttons SDL.ButtonRight
      (drag, stroke)
        | playing = strokes dt randomStroke (committed blocking g) (left SDL.Pressed, left SDL.Released, buttons SDL.ButtonLeft) (mx, my) (ssDrag s)
        | otherwise = (noDrag, Nothing)
      look = if steering drag then 0.0026 else 0
      input = Input
        { inForward = axis SDL.ScancodeW SDL.ScancodeS, inStrafe = axis SDL.ScancodeD SDL.ScancodeA
        , inTurn = mx * look + axis SDL.ScancodeRight SDL.ScancodeLeft * 2.2 * dt
        , inLook = -my * look + axis SDL.ScancodeUp SDL.ScancodeDown * 1.4 * dt
        , inRun = held SDL.ScancodeLShift || held SDL.ScancodeRShift, inJump = hit SDL.ScancodeF, inBlink = hit SDL.ScancodeSpace, inBlinkHeld = held SDL.ScancodeSpace
        , inUse = hit SDL.ScancodeE, inCast = hit SDL.ScancodeQ, inDrink = hit SDL.ScancodeH, inSpell = hit SDL.ScancodeR
        , inSwing = fst <$> stroke, inAimed = maybe False snd stroke, inGuard = blocking
        , inSheet = hit SDL.ScancodeTab, inInventory = hit SDL.ScancodeI, inMap = hit SDL.ScancodeM, inBack = hit SDL.ScancodeEscape
        , inChoice = listToMaybe [ n | (k, n) <- zip [SDL.Scancode1, SDL.Scancode2, SDL.Scancode3, SDL.Scancode4, SDL.Scancode5, SDL.Scancode6, SDL.Scancode7, SDL.Scancode8, SDL.Scancode9] [1 ..], hit k ]
        , inTravel = hit SDL.ScancodeT
        , inPick = listToMaybe [ d | (ks, d) <- [([SDL.ScancodeW, SDL.ScancodeUp], (0, 1)), ([SDL.ScancodeS, SDL.ScancodeDown], (0, -1)), ([SDL.ScancodeD, SDL.ScancodeRight], (1, 0)), ([SDL.ScancodeA, SDL.ScancodeLeft], (-1, 0))], any hit ks ] }
      note msg h = h { gLog = take 4 ((3, msg) : filter ((/= msg) . snd) (gLog h)) }
      settle h = moveTo (ssWorld s) h >>= \w -> writeIORef ref s { ssWorld = w, ssVolume = volume, ssGame = h, ssDrag = drag }
      restart w0 h = moveTo w0 h >>= \w -> writeIORef ref (Session w h noDrag (ssVolume s))
      volume = max 0 (min 10 (ssVolume s + (if hit SDL.ScancodeEquals then 1 else 0) - (if hit SDL.ScancodeMinus then 1 else 0)))
      stepped = step (ssWorld s) dt input g
      heard = cuesBetween (ssWorld s) g stepped
      quiet = ([] <$)
  cues <- if hit SDL.ScancodeF9
    then quiet $ savePath >>= loadFrom >>= \r -> case r of
      Loaded h -> restart (ssWorld s) (note "Game loaded." h)
      Missing -> settle (note "There is no saved game to load." g)
      Damaged -> settle (note "The saved game is damaged, and cannot be loaded." g)
    else if hit SDL.ScancodeF5 && gScreen g `elem` [Playing, Leaving]
      then quiet $ savePath >>= (`saveTo` g { gScreen = Playing }) >>= \ok -> settle (note (if ok then "Game saved." else "The game could not be saved.") g)
      else if gScreen g == Slain && hit SDL.ScancodeReturn
        then quiet $ let w = buildWorld (gSeed g) in restart w (newGame w (gSeed g))
        else heard <$ settle (if volume /= ssVolume s then note ("Volume " ++ show volume) stepped else stepped)
  -- In the middle of a game Escape only asks; see 'Leaving'.
  pure (hit SDL.ScancodeEscape && gScreen g `elem` [Title, Slain] || hit SDL.ScancodeReturn && gScreen g == Leaving, cues)
