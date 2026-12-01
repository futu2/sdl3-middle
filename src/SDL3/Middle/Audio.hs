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
  , PlaybackDevice
  , openPlaybackDevice
  , closePlaybackDevice
  , openStreamOnDevice
  , withPlaybackStream
  , withPlaybackStreamCallback
  , openPlaybackStreamCallback
  , openPlaybackStream
  , closeStream

    -- * Playing
  , queueSamples
  , queueAudioBytes
  , queuePlanarSamples
  , queuePlanarBytes
  , queuedSamples
  , framesToQueue
  , availableSamples
  , flushStream
  , clearStream
  , pauseStream
  , resumeStream
  , streamPaused

    -- * Volume
  , setStreamGain
  , getStreamGain

    -- * Loading files
  , loadWav
  , loadWavBytes

    -- * Escape hatch
  , StreamHandle
  , streamHandle
  ) where

import Control.Exception (bracket, mask, mask_, onException)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Int (Int8, Int16, Int32)
import Data.Word (Word8)
import Data.Text qualified as Text
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray, withArrayLen)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, castPtr, freeHaskellFunPtr, nullFunPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke)

import SDL3.Middle.Internal (check, checkPtr, constPtr, failWith, throwSdl, withText)
import SDL3.Sys.Audio qualified as SDL
import SDL3.Sys.Stdinc qualified as SDL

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
  | S8
  deriving stock (Eq, Ord, Show, Enum, Bounded)

sampleFormatValue :: SampleFormat -> SDL.SDL_AudioFormat
sampleFormatValue format = case format of
  S8 -> SDL.SDL_AUDIO_S8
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
frameCount spec bytes = bytes `div` (sampleWidth spec.format * max 1 spec.channels)

sampleWidth :: SampleFormat -> Int
sampleWidth = \case
  F32 -> 4
  S32 -> 4
  S16 -> 2
  S8 -> 1
  U8 -> 1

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

-- | One logical playback device on which SDL can mix multiple streams.
newtype PlaybackDevice = PlaybackDevice SDL.SDL_AudioDeviceID

-- | Open the default playback device. Unlike 'openPlaybackStream', this
-- device is already running when streams are bound to it.
openPlaybackDevice :: IO PlaybackDevice
openPlaybackDevice = do
  device <- SDL.openAudioDeviceSafe SDL.SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK (constPtr nullPtr)
  when (device == SDL.SDL_AudioDeviceID 0) (throwSdl "SDL_OpenAudioDevice")
  pure (PlaybackDevice device)

-- | Close the logical playback device, after closing its streams.
closePlaybackDevice :: PlaybackDevice -> IO ()
closePlaybackDevice (PlaybackDevice device) = SDL.closeAudioDeviceSafe device

-- | Create a stream and bind it to an existing playback device.
openStreamOnDevice :: PlaybackDevice -> Spec -> IO Stream
openStreamOnDevice (PlaybackDevice device) spec = mask_ $
  alloca \specPtr -> do
    poke specPtr (toAudioSpec spec)
    ptr <- SDL.createAudioStreamSafe (constPtr specPtr) (constPtr nullPtr)
      >>= checkPtr "SDL_CreateAudioStream"
    let stream = Stream ptr
    (SDL.bindAudioStreamSafe device ptr >>= check "SDL_BindAudioStream")
      `onException` closeStream stream
    pure stream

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
closeStream (Stream ptr) = SDL.destroyAudioStreamSafe ptr

-- | Append normalized, interleaved samples, encoding them in the stream's
-- input format. SDL copies the samples before this call returns.
queueSamples :: Stream -> [Float] -> IO ()
queueSamples _ [] = pure ()
queueSamples (Stream ptr) samples = do
  format <- inputFormat ptr
  withSamples format samples \buffer byteCount -> do
    bytes <- checkedCount "audio buffer size" byteCount
    SDL.putAudioStreamDataSafe ptr (constPtr (castPtr buffer)) bytes
      >>= check "SDL_PutAudioStreamData"

-- | Append interleaved PCM already encoded in the stream's input format.
-- SDL copies the buffer before returning.
queueAudioBytes :: Stream -> ByteString -> IO ()
queueAudioBytes _ bytes | ByteString.null bytes = pure ()
queueAudioBytes (Stream ptr) bytes = ByteString.useAsCStringLen bytes \(buffer, n) -> do
  count <- checkedCount "audio buffer size" n
  SDL.putAudioStreamDataSafe ptr (constPtr (castPtr buffer)) count
    >>= check "SDL_PutAudioStreamData"

-- | Append samples laid out channel by channel. Each channel must have the
-- same number of frames; reject ragged input before passing pointers to SDL.
queuePlanarSamples :: Stream -> [[Float]] -> IO ()
queuePlanarSamples _ [] = pure ()
queuePlanarSamples (Stream ptr) channels@(first : rest) = do
  let frames = length first
  unless (all ((== frames) . length) rest) $
    failWith "queuePlanarSamples: all channels must have the same length"
  unless (frames == 0) do
    frameTotal <- checkedCount "planar frame count" frames
    channelCount <- checkedCount "planar channel count" (length channels)
    format <- inputFormat ptr
    withChannels format channels \buffers ->
      withArray buffers \arrayPtr ->
        SDL.putAudioStreamPlanarDataSafe ptr (constPtr (castPtr arrayPtr)) channelCount frameTotal
          >>= check "SDL_PutAudioStreamPlanarData"
 where
  withChannels _ [] action = action []
  withChannels format (samples : more) action =
    withSamples format samples \buffer _ ->
      withChannels format more (action . (buffer :))

-- | Append PCM channels already encoded in the stream's input format.
-- Provide one plane per input channel; 'Nothing' is a silent plane.
queuePlanarBytes :: Stream -> Int -> [Maybe ByteString] -> IO ()
queuePlanarBytes _ 0 _ = pure ()
queuePlanarBytes (Stream ptr) frames planes = do
  input <- alloca \specPtr -> do
    SDL.getAudioStreamFormatSafe ptr specPtr nullPtr >>= check "SDL_GetAudioStreamFormat"
    peek specPtr >>= fromAudioSpec
  unless (frames > 0 && length planes == input.channels && all (maybe True (matches input.format)) planes) $
    failWith "queuePlanarBytes: invalid frame count, plane size, or channel count"
  count <- checkedCount "planar frame count" frames
  withPlanes planes \buffers -> withArray buffers \arrayPtr ->
    SDL.putAudioStreamPlanarDataSafe ptr (constPtr (castPtr arrayPtr)) (-1) count
      >>= check "SDL_PutAudioStreamPlanarData"
 where
  matches format pcm = toInteger (ByteString.length pcm) == toInteger frames * toInteger (sampleWidth format)
  withPlanes [] action = action []
  withPlanes (Nothing : rest) action = withPlanes rest (action . (nullPtr :))
  withPlanes (Just pcm : rest) action = ByteString.useAsCString pcm \buffer ->
    withPlanes rest (action . (buffer :))

inputFormat :: StreamHandle -> IO SampleFormat
inputFormat ptr = alloca \input -> do
  SDL.getAudioStreamFormatSafe ptr input nullPtr >>= check "SDL_GetAudioStreamFormat"
  spec <- peek input
  case [format | format <- [minBound .. maxBound], sampleFormatValue format == spec.format] of
    format : _ -> pure format
    [] -> failWith "audio stream has an unsupported input format"

checkedCount :: String -> Int -> IO Int32
checkedCount what n
  | toInteger n > toInteger (maxBound :: Int32) = failWith (what <> " exceeds SDL's limit")
  | otherwise = pure (fromIntegral n)

withSamples :: SampleFormat -> [Float] -> (Ptr () -> Int -> IO a) -> IO a
withSamples format samples action = case format of
  F32 -> withEncoded 4 samples
  S16 -> withEncoded 2 (map (fromIntegral . signed 32768) samples :: [Int16])
  S32 -> withEncoded 4 (map (fromIntegral . signed 2147483648) samples :: [Int32])
  S8 -> withEncoded 1 (map (fromIntegral . signed 128) samples :: [Int8])
  U8 -> withEncoded 1 (map (fromIntegral . (+ 128) . signed 128) samples :: [Word8])
 where
  withEncoded width encoded = withArrayLen encoded \count buffer -> action (castPtr buffer) (count * width)
  signed :: Integer -> Float -> Integer
  signed scale value
    | isNaN value = 0
    | value <= -1 = negate scale
    | value >= 1 = scale - 1
    | otherwise = min (scale - 1) (round (realToFrac value * fromInteger scale :: Double))

-- | Bytes currently waiting to play.
queuedSamples :: Stream -> IO Int
queuedSamples (Stream ptr) = fromIntegral <$> SDL.getAudioStreamQueuedSafe ptr

-- | Number of additional frames required to reach a target buffer depth.
-- Use the same spec that was passed to 'openPlaybackStream'.
framesToQueue :: Stream -> Spec -> Int -> IO Int
framesToQueue stream spec target = do
  bytes <- queuedSamples stream
  if bytes < 0
    then failWith "SDL_GetAudioStreamQueued failed"
    else pure (max 0 (target - frameCount spec bytes))

-- | Bytes that can be queued before the stream blocks.
availableSamples :: Stream -> IO Int
availableSamples (Stream ptr) = fromIntegral <$> SDL.getAudioStreamAvailableSafe ptr

-- | Throw away everything queued.
flushStream :: Stream -> IO ()
flushStream (Stream ptr) = SDL.flushAudioStreamSafe ptr >>= check "SDL_FlushAudioStream"

-- | Discard queued audio, for example after loading a different ROM.
clearStream :: Stream -> IO ()
clearStream (Stream ptr) = SDL.clearAudioStreamSafe ptr >>= check "SDL_ClearAudioStream"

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
loadWav path = withWavBuffer path \spec samplesPtr byteLength -> do
  let sampleCount = frameCount spec byteLength * max 1 spec.channels
  samples <- peekSamples spec (castPtr samplesPtr) sampleCount
  pure (spec, samples)

-- | Load a WAV without converting samples to floating point and back.
loadWavBytes :: FilePath -> IO (Spec, ByteString)
loadWavBytes path = withWavBuffer path \spec samplesPtr byteLength -> do
  pcm <- ByteString.packCStringLen (castPtr samplesPtr, byteLength)
  pure (spec, pcm)

withWavBuffer :: FilePath -> (Spec -> Ptr Word8 -> Int -> IO a) -> IO a
withWavBuffer path use =
  withText (Text.pack path) \cpath ->
    alloca \specPtr -> alloca \dataPtr -> alloca \lengthPtr -> mask \restore -> do
      ok <- SDL.loadWAVSafe (constPtr cpath) specPtr dataPtr lengthPtr
      check "SDL_LoadWAV" ok
      rawPtr <- peek dataPtr
      bracket (pure rawPtr) (SDL.free . castPtr) \samplesPtr -> restore do
        spec <- peek specPtr >>= fromAudioSpec
        byteLength <- fromIntegral <$> peek lengthPtr
        use spec (castPtr samplesPtr) byteLength

fromAudioSpec :: SDL.SDL_AudioSpec -> IO Spec
fromAudioSpec spec =
  case [f | f <- [minBound .. maxBound], sampleFormatValue f == spec.format] of
    f : _ -> pure Spec {frequency = fromIntegral spec.freq, channels = fromIntegral spec.channels, format = f}
    [] -> failWith "WAV has an unsupported sample format"

-- | Read interleaved samples into floats in @[-1, 1]@, converting from the
-- file's format.
peekSamples :: Spec -> Ptr () -> Int -> IO [Float]
peekSamples spec ptr count = mapM readOne [0 .. count - 1]
 where
  width = sampleWidth spec.format
  readOne i = do
    let at = castPtr ptr `plusPtr` (i * width)
    case spec.format of
      F32 -> peek (at :: Ptr Float)
      S32 -> (\v -> fromIntegral (v :: Int32) / 2147483648) <$> peek (at :: Ptr Int32)
      S16 -> (\v -> fromIntegral (v :: Int16) / 32768) <$> peek (at :: Ptr Int16)
      S8 -> (\v -> fromIntegral (v :: Int8) / 128) <$> peek (at :: Ptr Int8)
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
