-- | Port of SDL's multi-stream example. Independently loop two decoded WAVs
-- on one logical audio device; SDL resamples and mixes them.
module Examples.Audio04MultipleStreams (example) where

import Data.ByteString qualified as ByteString
import Control.Monad (forM, forM_, when)

import Examples.Common qualified as C
import SDL3.Middle

example :: C.Example
example = C.mkExampleIn [Audio] "examples/audio/multiple-streams" (Size 640 480)
  (\_ -> do
    device <- openPlaybackDevice
    forM ["sample.wav", "sword.wav"] \name -> do
      (spec, samples) <- C.assetPath name >>= loadWavBytes
      output <- openStreamOnDevice device spec
      pure (output, samples, ByteString.length samples))
  (\_ streams _ -> pure streams)
  \env streams -> do
    forM_ streams \(output, samples, byteLength) -> do
      queued <- queuedSamples output
      when (queued < byteLength) (queueAudioBytes output samples)
    clear env.renderer black
    pure streams
