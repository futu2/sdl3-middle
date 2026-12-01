-- | Port of @examples/audio/04-multiple-streams@ from SDL3.
--
-- Three independent streams, each with its own pitch. SDL mixes them for you,
-- so "play several sounds at once" needs no mixing code.
module Examples.Audio04MultipleStreams (example) where

import Data.Fixed (mod')
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text qualified as Text

import Examples.Common qualified as C
import Examples.Common ()

import SDL3.Middle

-- | One stream per voice, with the frequency it plays.
data Voice = Voice
  { stream :: !Stream
  , tone :: !Double
  , phase :: IORef Double
  }

data State = State
  { voices :: ![Voice]
  , totalFrames :: IORef Int
  }

sampleSpec :: Spec
sampleSpec = defaultSpec {frequency = 8000}

example :: C.Example
example =
  C.mkExampleIn
    [Audio]
    "examples/audio/multiple-streams"
    (Size 640 480)
    (\_ -> do
      voices <- mapM open [440, 554.37, 659.25]
      resumeAll voices
      State voices <$> newIORef 0)
    (\_ state _ -> pure state)
    \env state -> do
      counts <- traverse topUp state.voices
      modifyIORef' state.totalFrames (+ sum counts)
      generated <- readIORef state.totalFrames
      let r = env.renderer
      setDrawColor r (rgb 18 22 34)
      clearWithCurrent r
      setDrawColor r (rgb 240 180 60)
      drawDebugText r 16 16 "Three streams mixed by SDL."
      drawDebugText r 16 40 ("Frames generated across all streams: " <> Text.pack (show generated))
      pure state
 where
  open hz = do
    stream <- openPlaybackStream sampleSpec
    Voice stream hz <$> newIORef 0
  resumeAll = mapM_ (resumeStream . (.stream))

topUp :: Voice -> IO Int
topUp voice = do
  count <- framesToQueue voice.stream sampleSpec 512
  start <- readIORef voice.phase
  let step = 2 * pi * voice.tone / fromIntegral sampleSpec.frequency
      sample i = realToFrac (sin (start + step * fromIntegral i) * 0.2)
  queueSamples voice.stream (map sample [0 .. count - 1])
  writeIORef voice.phase ((start + step * fromIntegral count) `mod'` (2 * pi))
  pure count
