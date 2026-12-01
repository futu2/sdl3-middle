-- | Port of @examples/audio/01-simple-playback@ from SDL3.
--
-- Generates a sine wave and feeds it to the speakers. This is the
-- buffer-topping style: no audio callback, just append samples as the buffer
-- drains, which is what most games do.
--
-- The stream is opened once in @appInit@ and topped up each frame. SDL's
-- device starts paused, so the example resumes it explicitly.
module Examples.Audio01SimplePlayback (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

sampleSpec :: Spec
sampleSpec = defaultSpec {frequency = 8000}

data State = State
  { stream :: !Stream
  , totalFrames :: IORef Int
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/simple-playback"
    (Size 640 480)
    (\_ -> do
      stream <- openPlaybackStream sampleSpec
      resumeStream stream
      State stream <$> newIORef 0)
    (\_ state _ -> pure state)
    \env state -> do
      -- Top the buffer up, then draw what has been generated so far.
      generated <- topUp state
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Playing a 440 Hz sine wave."
      drawDebugText r 16 40 ("Frames generated: " <> Text.pack (show generated))
      pure state

-- | Fill only the space below the target; keep the oscillator continuous.
topUp :: State -> IO Int
topUp state = do
  count <- framesToQueue state.stream sampleSpec 512
  start <- readIORef state.totalFrames
  let rate = sampleSpec.frequency
      sample i = sin (2 * pi * 440 * fromIntegral (i `mod` rate) / fromIntegral rate)
  queueSamples state.stream (map sample [start .. start + count - 1])
  writeIORef state.totalFrames (start + count)
  pure (start + count)
