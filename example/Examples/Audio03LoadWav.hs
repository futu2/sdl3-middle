-- | Port of SDL's WAV example: decode sample.wav and loop it through a stream.
module Examples.Audio03LoadWav (example) where

import Data.ByteString qualified as ByteString
import Control.Monad (when)

import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleIn [Audio] "examples/audio/load-wav" (Size 640 480)
  (\_ -> do
    (spec, samples) <- C.assetPath "sample.wav" >>= loadWavBytes
    output <- openPlaybackStream spec
    resumeStream output
    pure (output, samples, ByteString.length samples))
  (\_ state _ -> pure state)
  \env state@(output, samples, byteLength) -> do
    queued <- queuedSamples output
    when (queued < byteLength) (queueAudioBytes output samples)
    clearWithCurrent env.renderer
    pure state
