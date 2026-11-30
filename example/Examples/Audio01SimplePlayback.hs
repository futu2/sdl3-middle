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
import Examples.Common (Env (..))

import SDL3.High

toneHz :: Float
toneHz = 440

-- | Frames generated per frame of animation: small enough that the buffer
-- never grows without bound.
chunkFrames :: Int
chunkFrames = 512

data State = State
  { stream :: !Stream
  , phase :: IORef Float
  , totalFrames :: IORef Int
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/simple-playback"
    (Size 640 480)
    (\_ -> do
      stream <- openPlaybackStream defaultSpec {frequency = 8000}
      resumeStream stream
      phase <- newIORef 0
      totalFrames <- newIORef 0
      pure (State stream phase totalFrames))
    (\_ state _ -> pure state)
    \env state -> do
      -- Top the buffer up, then draw what has been generated so far.
      topUp state
      generated <- readIORef state.totalFrames
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Playing a 440 Hz sine wave."
      drawDebugText r 16 40 ("Frames generated: " <> Text.pack (show generated))
      pure state

-- | Append one chunk of sine wave, advancing the phase so successive chunks
-- join without a click.
topUp :: State -> IO ()
topUp state = do
  start <- readIORef state.phase
  let increment = 2 * pi * toneHz / 8000
      samples = [sin (start + increment * fromIntegral i) | i <- [0 .. chunkFrames - 1]]
  writeIORef state.phase (start + increment * fromIntegral chunkFrames)
  queueSamples state.stream samples
  queued <- queuedSamples state.stream
  -- Keeping the queue short is what keeps latency low.
  _ <- pure queued
  readIORef state.totalFrames >>= writeIORef state.totalFrames . (+ chunkFrames)
  pure ()
