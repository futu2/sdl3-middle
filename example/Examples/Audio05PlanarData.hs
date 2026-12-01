-- | Port of @examples/audio/05-planar-data@ from SDL3.
--
-- Planar audio keeps each channel in its own run of samples instead of
-- interleaving them. It is the layout synthesis code usually produces, and
-- SDL converts it on the way to the device with 'queuePlanarSamples'.
module Examples.Audio05PlanarData (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

sampleSpec :: Spec
sampleSpec = defaultSpec {frequency = 8000, channels = 2}

data State = State
  { stream :: !Stream
  , phase :: IORef Int
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/planar-data"
    (Size 640 480)
    (\_ -> do
      stream <- openPlaybackStream sampleSpec
      resumeStream stream
      phase <- newIORef 0
      pure (State stream phase))
    (\_ state _ -> pure state)
    \env state -> do
      count <- framesToQueue state.stream sampleSpec 512
      start <- readIORef state.phase
      let rate = sampleSpec.frequency
          samples frequency =
            [ sin (2 * pi * frequency * fromIntegral (i `mod` rate) / fromIntegral rate) * 0.3
            | i <- [start .. start + count - 1]
            ]
      queuePlanarSamples state.stream [samples 440, samples 660]
      writeIORef state.phase ((start + count) `mod` rate)
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Planar stereo: two channels, two frequencies."
      drawDebugText r 16 40 "440 Hz left, 660 Hz right."
      pure state
