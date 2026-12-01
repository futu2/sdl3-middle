-- | Port of SDL's queued playback example. Feed 512 samples of a 440 Hz
-- sine wave whenever the stream has less than half a second queued.
module Examples.Audio01SimplePlayback (example, sineSamples, sineRate) where

import Control.Monad (when)
import Data.IORef (newIORef, readIORef, writeIORef)

import Examples.Common qualified as C
import SDL3.Middle

sineRate :: Int
sineRate = 8000

sineSamples :: Int -> Int -> [Float]
sineSamples start count = [sin (phase i * 2 * pi) | i <- [start .. start + count - 1]]
 where
  phase i = fromIntegral (i * 440) / fromIntegral sineRate

example :: C.Example
example = C.mkExampleIn [Audio] "examples/audio/simple-playback" (Size 640 480)
  (\_ -> do
    stream <- openPlaybackStream defaultSpec {frequency = sineRate}
    resumeStream stream
    counter <- newIORef 0
    pure (stream, counter))
  (\_ state _ -> pure state)
  \env state@(stream, counter) -> do
    bytes <- queuedSamples stream
    when (bytes < sineRate * 4 `div` 2) do
      start <- readIORef counter
      queueSamples stream (sineSamples start 512)
      writeIORef counter ((start + 512) `mod` sineRate)
    clearWithCurrent env.renderer
    pure state
