-- | Port of SDL's callback playback example: feed the same 440 Hz tone as
-- simple-playback, in batches of at most 128 samples on SDL's audio thread.
module Examples.Audio02SimplePlaybackCallback (example) where

import Control.Monad (when)
import Data.IORef (newIORef, readIORef, writeIORef)

import Examples.Audio01SimplePlayback (sineRate, sineSamples)
import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleIn [Audio] "examples/audio/simple-playback-callback" (Size 640 480)
  (\_ -> do
    counter <- newIORef 0
    stream <- openPlaybackStreamCallback defaultSpec {frequency = sineRate} \s bytes -> do
      let feed remaining = when (remaining > 0) do
            start <- readIORef counter
            let n = min 128 remaining
            queueSamples s (sineSamples start n)
            writeIORef counter ((start + n) `mod` sineRate)
            feed (remaining - n)
      feed (bytes `div` 4)
    resumeStream stream)
  (\_ state _ -> pure state)
  (\env () -> clearWithCurrent env.renderer)
