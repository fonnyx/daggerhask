-- | Feeds the mixer's output to an SDL audio device.
module Audio (Audio, openAudio, feed, closeAudio, wav, wavStereo) where

import Control.Concurrent (forkIO)
import Control.Exception (evaluate, finally)
import Control.Monad (void, when)
import qualified Data.ByteString as B
import Data.Bits (shiftR)
import Data.Int (Int16)
import Data.IORef
import Data.List (find)
import Data.Maybe (isNothing)
import qualified Data.Vector.Storable as S
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr, nullFunPtr, nullPtr)
import qualified SDL.Raw as Raw
import System.IO (hPutStrLn, stderr)

import Daggerhask.Music
import Daggerhask.Sound

-- | The device, the mixer, the pieces of music that are ready, latest first, and whether
-- another is being got ready.
data Audio = Audio Word32 (IORef Mixer) (IORef [Reel]) (IORef Bool)

-- | Open the default output. Without one the game carries on in silence.
openAudio :: IO (Maybe Audio)
openAudio = do
  ok <- Raw.initSubSystem Raw.SDL_INIT_AUDIO
  dev <- if ok /= 0 then pure 0 else
    with (Raw.AudioSpec (fromIntegral sampleRate) Raw.SDL_AUDIO_S16SYS 2 0 512 0 nullFunPtr nullPtr) $ \want ->
      alloca $ \got -> Raw.openAudioDevice nullPtr 0 want got 0
  if dev == 0
    then hPutStrLn stderr "No audio device; playing without sound." >> pure Nothing
    else do
      Raw.pauseAudioDevice dev 0
      Just <$> (Audio dev <$> newIORef newMixer <*> newIORef [] <*> newIORef False)

-- | Find a piece of music for the mixer. One that is not ready is performed in
-- the background, which takes a few seconds. Until then its kin can play on, but nothing else.
request :: Audio -> Maybe Piece -> Mixer -> IO (Maybe Reel)
request (Audio _ _ ready busy) wanted mixer = case wanted of
  Nothing -> pure Nothing
  Just p -> do
    reels <- readIORef ready
    working <- readIORef busy
    let found = find ((== pieceName p) . rlName) reels
        standIn = find (\r -> rlKin r == kin p && rlName r `elem` musicPlaying mixer) reels
    when (isNothing found && not working) $ do
      writeIORef busy True
      void . forkIO $ flip finally (atomicWriteIORef busy False) $ do
        r <- evaluate (reel p)
        _ <- evaluate (rlTune r)
        _ <- evaluate (rlFight r)
        -- Each is some 20 MB, so only the last few are kept.
        atomicModifyIORef' ready (\rs -> (r : take 3 rs, ()))
    pure (maybe standIn Just found)

-- | Start new sounds and top the queue up to about 70 ms. Music is a piece and
-- how loud it and its overlay for fights should be.
feed :: Audio -> Float -> (Sound -> Float) -> (Maybe Piece, Float, Float) -> [Cue] -> IO ()
feed audio@(Audio dev ref _ _) volume beds (piece, tune, fight) cues = do
  queued <- Raw.getQueuedAudioSize dev
  before <- readIORef ref
  music <- request audio piece before
  let mixer = playMusic music tune fight (addCues cues before)
  let missing = sampleRate * 7 `div` 100 - fromIntegral queued `div` 4
      (block, mixer') = mixBlock volume beds missing mixer
  if missing <= 0 then writeIORef ref mixer else do
    writeIORef ref mixer'
    _ <- S.unsafeWith (U.convert block) $ \ptr -> Raw.queueAudio dev (castPtr ptr) (fromIntegral (missing * 4))
    pure ()

closeAudio :: Audio -> IO ()
closeAudio (Audio dev _ _ _) = Raw.closeAudioDevice dev

-- | A 16-bit WAV file, mono or stereo.
wav :: Wave -> B.ByteString
wav = wavOf 1 . U.map (\x -> round (32000 * x))

wavStereo :: Track -> B.ByteString
wavStereo = wavOf 2

wavOf :: Int -> U.Vector Int16 -> B.ByteString
wavOf channels w = B.concat [ B.pack (map ch "RIFF"), le 4 (36 + size), B.pack (map ch "WAVEfmt "), le 4 16, le 2 1, le 2 channels
                            , le 4 sampleRate, le 4 (sampleRate * 2 * channels), le 2 (2 * channels), le 2 16, B.pack (map ch "data"), le 4 size, body ]
  where
    size = 2 * U.length w
    body = fst (B.unfoldrN size (\i -> Just (fromIntegral ((w U.! (i `quot` 2)) `shiftR` (8 * (i `rem` 2))), i + 1)) 0)
    ch = fromIntegral . fromEnum
    le :: Int -> Int -> B.ByteString
    le k n = B.pack [ fromIntegral (n `shiftR` (8 * i)) | i <- [0 .. k - 1] ]
