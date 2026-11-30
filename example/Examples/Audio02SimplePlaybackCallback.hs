-- | Port of @examples/audio/02-simple-playback-callback@ from SDL3.
--
-- The same 440 Hz tone as the first audio example, but fed from SDL's audio
-- callback instead of being topped up once per frame.
--
-- The callback runs on SDL's audio thread and must not block, so it generates
-- its samples inline. That is the trade against buffer-topping: a callback
-- cannot drift or miss a deadline, but it also cannot do anything expensive.
--
-- The phase lives in an 'IORef' because the callback fires repeatedly and each
-- call has to continue where the last one stopped, or the tone clicks.
module Examples.Audio02SimplePlaybackCallback (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High

toneHz :: Float
toneHz = 440

sampleRate :: Float
sampleRate = 8000

data State = State
  { stream :: !Stream
  , emitted :: IORef Int
  }

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/simple-playback-callback"
    (Size 640 480)
    (\_ -> do
      counter <- newIORef 0
      stream <-
        openPlaybackStreamCallback
          defaultSpec {frequency = 8000}
          (\s bytes -> do
             -- SDL asks for a number of bytes of mono float samples.
             let need = max 0 (bytes `div` 4)
             start <- readIORef counter
             let generated =
                   [ sin (2 * pi * toneHz * fromIntegral (start + i) / sampleRate)
                   | i <- [0 .. need - 1]
                   ]
             queueSamples s generated
             writeIORef counter ((start + need) `mod` 8000))
      resumeStream stream
      pure (State stream counter))
    (\_ state _ -> pure state)
    \env state -> do
      emitted <- readIORef state.emitted
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "440 Hz tone, fed from SDL's audio callback."
      drawDebugText r 16 40 "The callback runs on SDL's audio thread."
      drawDebugText r 16 64 ("Samples emitted: " <> Text.pack (show emitted))
      pure state
