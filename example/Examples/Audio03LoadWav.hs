-- | Port of @examples/audio/03-load-wav@ from SDL3.
--
-- Plays a whole buffer of samples, topping the queue up whenever it runs low.
--
-- The C original loads @sample.wav@ from the program's directory. This port
-- generates the samples instead: the bindings ship no audio assets, and a
-- generated tone exercises exactly the same queue-and-refill path.
module Examples.Audio03LoadWav (example) where

import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

-- | How many sample frames the pretend file holds.
wavFrames :: Int
wavFrames = 4000

data State = State
  { stream :: !Stream
  , samples :: ![Float]
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/load-wav"
    (Size 640 480)
    (\_ -> do
      -- Stand-in for a decoded WAV file: a rising tone.
      let samples = [sin (fromIntegral i / 20) * 0.4 | i <- [0 .. wavFrames - 1]]
      stream <- openPlaybackStream defaultSpec {frequency = 22050}
      resumeStream stream
      pure (State stream samples))
    (\_ state _ -> pure state)
    \env state -> do
      -- Refill whenever the queue runs low, as the C original does.
      queued <- queuedSamples state.stream
      let needed = length state.samples * 4
      if queued < needed then queueSamples state.stream state.samples else pure ()
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Playing a generated WAV-length buffer."
      drawDebugText r 16 40 ("Sample frames: " <> Text.pack (show wavFrames))
      drawDebugText r 16 64 ("Queued bytes before refill: " <> Text.pack (show queued))
      pure state
