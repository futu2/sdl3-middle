-- | Audio playback.
--
-- SDL's audio API is built around /streams/. A 'Stream' connects a format you
-- find convenient to whatever the hardware actually wants: you hand it samples
-- as mono @Float@s at 8 kHz, say, and SDL resamples and converts to 48 kHz
-- stereo @S16@ on the way out. That means an application never has to care
-- what the sound card is configured for.
--
-- The usual shape is to keep a stream open for the program's lifetime and feed
-- it as the buffer drains:
--
-- > withSdl [Audio, Events] $ withPlaybackStream (Spec 8000 1) \stream -> do
-- >   resumeStream stream
-- >   feedLoop stream
--
-- Feeding is not real-time: 'queueSamples' appends to SDL's buffer and returns
-- immediately, so a game can top the buffer up once per frame rather than from
-- a callback. That is far easier to get right than audio callbacks, and it is
-- what most games do. For sample-accurate synthesis, use the callback-based
-- API instead — see 'withPlaybackStreamCallback'.
--
-- Samples are given as 'Float' in @[-1, 1]@ regardless of the device format,
-- because that is the format that makes mixing arithmetic simple.
module SDL3.Middle.Audio
  ( -- * Describing audio
    Spec (..)
  , SampleFormat (..)
  , defaultSpec
  , frameCount

    -- * Streams
  , Stream
  , withPlaybackStream
  , withPlaybackStreamCallback
  , openPlaybackStreamCallback
  , openPlaybackStream
  , closeStream

    -- * Playing
  , queueSamples
  , queuePlanarSamples
  , queuedSamples
  , availableSamples
  , flushStream
  , pauseStream
  , resumeStream
  , streamPaused

    -- * Volume
  , setStreamGain
  , getStreamGain

    -- * Loading files
  , loadWav

    -- * Escape hatch
  , StreamHandle
  , streamHandle
  ) where

import Control.Exception (bracket)
import Data.Int (Int16, Int32)
import Data.Word (Word8)
import Data.Text qualified as Text
import Foreign.Marshal.Alloc (alloca, mallocBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke, pokeElemOff)

import SDL3.Middle.Internal (check, checkPtr, constPtr, withText)
import SDL3.Sys.Audio qualified as SDL

-- | The raw SDL stream type.
type StreamHandle = Ptr SDL.SDL_AudioStream

-- | An open audio stream.
newtype Stream = Stream StreamHandle

-- | The raw SDL stream pointer, for calls this module does not wrap.
streamHandle :: Stream -> StreamHandle
streamHandle (Stream ptr) = ptr

instance Show Stream where
  show (Stream ptr) = "Stream " <> show ptr

-- | The sample format a stream starts in.
--
-- 'F32' is the one to choose: it is what mixing wants, and SDL converts it to
-- whatever the device uses.
data SampleFormat
  = F32
  | S16
  | S32
  | U8
  deriving stock (Eq, Ord, Show, Enum, Bounded)

sampleFormatValue :: SampleFormat -> SDL.SDL_AudioFormat
sampleFormatValue format = case format of
  F32 -> SDL.SDL_AUDIO_F32
  S16 -> SDL.SDL_AUDIO_S16
  S32 -> SDL.SDL_AUDIO_S32
  U8 -> SDL.SDL_AUDIO_U8

-- | What a stream expects, or what a device prefers.
data Spec = Spec
  { -- | Sample rate in Hz.
    frequency :: !Int
  , -- | Channel count: 1 for mono, 2 for stereo.
    channels :: !Int
  , -- | How each sample is encoded. Defaults to 'F32'.
    format :: !SampleFormat
  }
  deriving stock (Eq, Show)

-- | Mono float samples at 48 kHz, the most forgiving default.
defaultSpec :: Spec
defaultSpec = Spec {frequency = 48000, channels = 1, format = F32}

-- | How many sample frames a byte count at this spec represents.
frameCount :: Spec -> Int -> Int
frameCount spec bytes =
  let bytesPerSample = case spec.format of
        F32 -> 4
        S32 -> 4
        S16 -> 2
        U8 -> 1
   in bytes `div` (max 1 (bytesPerSample * max 1 spec.channels))

-- | The SDL struct a spec maps to.
toAudioSpec :: Spec -> SDL.SDL_AudioSpec
toAudioSpec spec =
  SDL.SDL_AudioSpec
    (sampleFormatValue spec.format)
    (fromIntegral spec.channels)
    (fromIntegral spec.frequency)

-- | Open a stream feeding the default playback device, and close it after.
withPlaybackStream :: Spec -> (Stream -> IO a) -> IO a
withPlaybackStream spec = bracket (openPlaybackStream spec) closeStream

-- | Open a stream feeding the default playback device.
--
-- SDL starts the device paused; call 'resumeStream' to hear anything.
openPlaybackStream :: Spec -> IO Stream
openPlaybackStream spec =
  alloca \specPtr -> do
    poke specPtr (toAudioSpec spec)
    ptr <- SDL.openAudioDeviceStreamSafe SDL.SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK (constPtr specPtr) (SDL.SDL_AudioStreamCallback nullFunPtr) (castPtr nullPtr)
    Stream <$> checkPtr "SDL_OpenAudioDeviceStream" ptr

-- | The C signature SDL calls when it needs more audio: user data, the stream,
-- how many additional bytes it can take, and the total requested.
type RawFeed = Ptr () -> Ptr () -> Int32 -> Int32 -> IO ()

foreign import ccall "wrapper"
  mkFeedWrapper :: RawFeed -> IO (FunPtr RawFeed)

-- | Open a stream whose buffer SDL refills by calling back into Haskell.
--
-- The callback runs on SDL's audio thread, so it must not block or allocate
-- unboundedly; it should just fill the buffer and return. 'queueSamples' is
-- the friendlier API for everything else.
--
-- The callback receives the number of additional bytes the stream can accept
-- and the total the device requested. A typical implementation generates that
-- many bytes and queues them.
withPlaybackStreamCallback :: Spec -> (Stream -> Int -> IO ()) -> (Stream -> IO a) -> IO a
withPlaybackStreamCallback spec feed body =
  bracket acquire release (body . fst)
 where
  acquire = do
    -- The callback wrapper is allocated once and freed with the stream.
    raw <- mkFeedWrapper \_userData streamPtr additional _total -> do
      let stream = Stream (castPtr streamPtr)
      feed stream (fromIntegral additional)
    alloca \specPtr ->
      alloca \funPtrPtr -> do
        poke specPtr (toAudioSpec spec)
        poke funPtrPtr raw
        streamPtr <-
          SDL.openAudioDeviceStreamSafe
            SDL.SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK
            (constPtr specPtr)
            (SDL.SDL_AudioStreamCallback (castFunPtr raw))
            (castPtr nullPtr)
        stream <- Stream <$> checkPtr "SDL_OpenAudioDeviceStream" streamPtr
        pure (stream, raw)
  release (stream, raw) = do
    closeStream stream
    freeHaskellFunPtr raw

-- | Close a stream, stopping its device.
closeStream :: Stream -> IO ()
closeStream (Stream ptr) = SDL.destroyAudioStream ptr

-- | Append samples to the stream's buffer.
--
-- The samples are interleaved and in the stream's own format, so a stereo
-- stream expects @[left, right, left, right, …]@. Returns immediately: this
-- does not wait for the data to play.
queueSamples :: Stream -> [Float] -> IO ()
queueSamples (Stream ptr) samples
  | null samples = pure ()
  | otherwise = do
      let count = length samples
      buffer <- mallocBytes (count * 4) :: IO (Ptr Float)
      mapM_ (\(i, value) -> pokeElemOff buffer i value) (zip [0 :: Int ..] samples)
      ok <- SDL.putAudioStreamDataSafe ptr (constPtr (castPtr buffer)) (fromIntegral (count * 4))
      check "SDL_PutAudioStreamData" ok

-- | Append samples laid out channel-by-channel rather than interleaved.
--
-- Each list holds one channel's samples in order. This is the layout
-- synthesis code naturally produces, and SDL interleaves it on the way out.
queuePlanarSamples :: Stream -> [[Float]] -> IO ()
queuePlanarSamples (Stream ptr) channels
  | null channels = pure ()
  | any null channels = pure ()
  | otherwise =
      withChannelBuffers channels \arrayPtr channelCount frameTotal _cycle ->
        SDL.putAudioStreamPlanarDataSafe
          ptr
          (constPtr (castPtr arrayPtr))
          (fromIntegral channelCount)
          (fromIntegral frameTotal)
          >>= check "SDL_PutAudioStreamPlanarData"

-- | Allocate one buffer per channel, fill them, and hand the array to the
-- callback. The buffers and the array live for the duration of the call.
withChannelBuffers :: [[Float]] -> (Ptr (Ptr ()) -> Int -> Int -> [Ptr Float] -> IO a) -> IO a
withChannelBuffers channelLists action =
  allocaArray (max 1 (length channelLists)) \arrayPtr -> do
    buffers <- mapM allocateChannel channelLists
    mapM_ (\(i, b) -> pokeElemOff arrayPtr i (castPtr b)) (zip [0 :: Int ..] buffers)
    let frames = case channelLists of
          (first : _) -> length first
          -- Unreachable: the guard above returns for any empty channel.
          [] -> 0
    action arrayPtr (length channelLists) frames buffers
 where
  allocateChannel values = do
    buffer <- mallocBytes (length values * 4) :: IO (Ptr Float)
    mapM_ (\(i, v) -> pokeElemOff buffer i v) (zip [0 :: Int ..] values)
    pure buffer

-- | Bytes currently waiting to play.
queuedSamples :: Stream -> IO Int
queuedSamples (Stream ptr) = fromIntegral <$> SDL.getAudioStreamQueuedSafe ptr

-- | Bytes that can be queued before the stream blocks.
availableSamples :: Stream -> IO Int
availableSamples (Stream ptr) = fromIntegral <$> SDL.getAudioStreamAvailableSafe ptr

-- | Throw away everything queued.
flushStream :: Stream -> IO ()
flushStream (Stream ptr) = SDL.flushAudioStreamSafe ptr >>= check "SDL_FlushAudioStream"

-- | Pause playback, keeping the queue.
pauseStream :: Stream -> IO ()
pauseStream (Stream ptr) =
  SDL.pauseAudioStreamDeviceSafe ptr >>= check "SDL_PauseAudioStreamDevice"

-- | Start or resume playback.
resumeStream :: Stream -> IO ()
resumeStream (Stream ptr) =
  SDL.resumeAudioStreamDeviceSafe ptr >>= check "SDL_ResumeAudioStreamDevice"

-- | Is the stream paused?
streamPaused :: Stream -> IO Bool
streamPaused (Stream ptr) = SDL.audioStreamDevicePausedSafe ptr

-- | Set the stream's volume, where @1@ is unchanged.
setStreamGain :: Stream -> Float -> IO ()
setStreamGain (Stream ptr) gain =
  SDL.setAudioStreamGainSafe ptr gain >>= check "SDL_SetAudioStreamGain"

-- | The stream's current volume.
getStreamGain :: Stream -> IO Float
getStreamGain (Stream ptr) = SDL.getAudioStreamGainSafe ptr

-- | Load a WAV file into memory.
--
-- Returns the samples converted to float, together with the file's own spec.
-- WAV is the only format SDL decodes without SDL_mixer.
loadWav :: FilePath -> IO (Spec, [Float])
loadWav path =
  withText (Text.pack path) \cpath ->
    alloca \specPtr -> alloca \dataPtr -> alloca \lengthPtr -> do
      ok <- SDL.loadWAVSafe (constPtr cpath) specPtr dataPtr lengthPtr
      check "SDL_LoadWAV" ok
      spec <- peek specPtr
      rawPtr <- peek dataPtr
      byteLength <- peek lengthPtr
      let spec' = fromAudioSpec spec
          sampleCount = frameCount spec' (fromIntegral byteLength) * max 1 spec'.channels
      samples <- peekSamples spec' (castPtr rawPtr) sampleCount
      pure (spec', samples)

fromAudioSpec :: SDL.SDL_AudioSpec -> Spec
fromAudioSpec spec =
  Spec
    { frequency = fromIntegral spec.freq
    , channels = fromIntegral spec.channels
    , format = case spec.format of
        f | f == SDL.SDL_AUDIO_S16 -> S16
          | f == SDL.SDL_AUDIO_S32 -> S32
          | f == SDL.SDL_AUDIO_U8 -> U8
          | otherwise -> F32
    }


-- | Read interleaved samples into floats in @[-1, 1]@, converting from the
-- file's format.
peekSamples :: Spec -> Ptr () -> Int -> IO [Float]
peekSamples spec ptr count = mapM readOne [0 .. count - 1]
 where
  width = case spec.format of
    F32 -> 4
    S32 -> 4
    S16 -> 2
    U8 -> 1
  readOne i = do
    let at = castPtr ptr `plusPtr` (i * width)
    case spec.format of
      F32 -> peek (at :: Ptr Float)
      S32 -> (\v -> fromIntegral (v :: Int32) / 2147483648) <$> peek (at :: Ptr Int32)
      S16 -> (\v -> fromIntegral (v :: Int16) / 32768) <$> peek (at :: Ptr Int16)
      U8 -> (\v -> (fromIntegral (v :: Word8) - 128) / 128) <$> peek (at :: Ptr Word8)

-- | Open a callback-fed stream and return it.
--
-- The caller owns the callback's lifetime: 'closeStream' releases it. Prefer
-- 'withPlaybackStreamCallback' when the stream lives inside one scope.
openPlaybackStreamCallback :: Spec -> (Stream -> Int -> IO ()) -> IO Stream
openPlaybackStreamCallback spec feed = do
  raw <- mkFeedWrapper \_userData streamPtr additional _total ->
    feed (Stream (castPtr streamPtr)) (fromIntegral additional)
  alloca \specPtr -> do
    poke specPtr (toAudioSpec spec)
    streamPtr <-
      SDL.openAudioDeviceStreamSafe
        SDL.SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK
        (constPtr specPtr)
        (SDL.SDL_AudioStreamCallback (castFunPtr raw))
        (castPtr nullPtr)
    Stream <$> checkPtr "SDL_OpenAudioDeviceStream" streamPtr
