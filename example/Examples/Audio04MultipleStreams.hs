-- | Port of @examples/audio/04-multiple-streams@ from SDL3.
--
-- Three independent streams, each with its own pitch. SDL mixes them for you,
-- so "play several sounds at once" needs no mixing code.
module Examples.Audio04MultipleStreams (example) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

-- | One stream per voice, with the frequency it plays.
data Voice = Voice
  { stream :: !Stream
  , tone :: !Float
  }

data State = State
  { voices :: ![Voice]
  , phase :: IORef Float
  , totalFrames :: IORef Int
  }

-- | How many sample frames every voice adds per animation frame.
chunkFrames :: Int
chunkFrames = 256

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/multiple-streams"
    (Size 640 480)
    (\_ -> do
      voices <- mapM open [440, 554.37, 659.25]
      resumeAll voices
      phase <- newIORef 0
      totalFrames <- newIORef 0
      pure (State voices phase totalFrames))
    (\_ state _ -> pure state)
    \env state -> do
      start <- readIORef state.phase
      let increment f = 2 * pi * f / 8000
      mapM_
        (\voice ->
           let samples = [sin (start + increment voice.tone * fromIntegral i) * 0.2 | i <- [0 .. chunkFrames - 1]]
            in queueSamples voice.stream samples)
        state.voices
      writeIORef state.phase (start + increment 1 * fromIntegral chunkFrames)
      readIORef state.totalFrames >>= writeIORef state.totalFrames . (+ chunkFrames)
      generated <- readIORef state.totalFrames
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Three streams mixed by SDL."
      drawDebugText r 16 40 ("Frames generated: " <> Text.pack (show generated))
      pure state
 where
  open hz = Voice <$> openPlaybackStream (defaultSpec {frequency = 8000}) <*> pure hz
  resumeAll = mapM_ \(Voice stream_ _) -> resumeStream stream_
