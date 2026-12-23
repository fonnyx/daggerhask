-- | Feeds the mixer's output to an SDL audio device.
module Audio (Audio, openAudio, feed, closeAudio, wav) where

import qualified Data.ByteString as B
import Data.Bits (shiftR)
import Data.Int (Int16)
import Data.IORef
import qualified Data.Vector.Storable as S
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr, nullFunPtr, nullPtr)
import qualified SDL.Raw as Raw
import System.IO (hPutStrLn, stderr)

import Daggerhask.Sound

data Audio = Audio Word32 (IORef Mixer)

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
      Just . Audio dev <$> newIORef newMixer

-- | Start new sounds and top the queue up to about 70 ms.
feed :: Audio -> Float -> (Sound -> Float) -> [Cue] -> IO ()
feed (Audio dev ref) volume beds cues = do
  queued <- Raw.getQueuedAudioSize dev
  mixer <- addCues cues <$> readIORef ref
  let missing = sampleRate * 7 `div` 100 - fromIntegral queued `div` 4
      (block, mixer') = mixBlock volume beds missing mixer
  if missing <= 0 then writeIORef ref mixer else do
    writeIORef ref mixer'
    _ <- S.unsafeWith (U.convert block) $ \ptr -> Raw.queueAudio dev (castPtr ptr) (fromIntegral (missing * 4))
    pure ()

closeAudio :: Audio -> IO ()
closeAudio (Audio dev _) = Raw.closeAudioDevice dev

-- | A mono 16-bit WAV file.
wav :: Wave -> B.ByteString
wav w = B.concat [ B.pack (map ch "RIFF"), le 4 (36 + size), B.pack (map ch "WAVEfmt "), le 4 16, le 2 1, le 2 1
                 , le 4 sampleRate, le 4 (sampleRate * 2), le 2 2, le 2 16, B.pack (map ch "data"), le 4 size, body ]
  where
    size = 2 * U.length w
    body = B.pack (concat [ [fromIntegral s, fromIntegral (s `shiftR` 8)] | x <- U.toList w, let s = round (32000 * x) :: Int16 ])
    ch = fromIntegral . fromEnum
    le :: Int -> Int -> B.ByteString
    le k n = B.pack [ fromIntegral (n `shiftR` (8 * i)) | i <- [0 .. k - 1] ]
