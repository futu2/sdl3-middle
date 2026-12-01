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

chunkFrames :: Int
chunkFrames = 256

data State = State
  { stream :: !Stream
  , phase :: IORef Float
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/planar-data"
    (Size 640 480)
    (\_ -> do
      stream <- openPlaybackStream defaultSpec {frequency = 8000, channels = 2}
      resumeStream stream
      phase <- newIORef 0
      pure (State stream phase))
    (\_ state _ -> pure state)
    \env state -> do
      start <- readIORef state.phase
      -- Two channels, generated separately: left a fifth up, right a fifth down.
      let left = [sin ((start + 2 * pi * 440 * fromIntegral i / 8000)) * 0.3 | i <- [0 .. chunkFrames - 1]]
          right = [sin ((start + 2 * pi * 660 * fromIntegral i / 8000)) * 0.3 | i <- [0 .. chunkFrames - 1]]
      queuePlanarSamples state.stream [left, right]
      writeIORef state.phase (start + 2 * pi * 440 * fromIntegral chunkFrames / 8000)
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Planar stereo: two channels, two frequencies."
      drawDebugText r 16 40 "440 Hz left, 660 Hz right."
      pure state
