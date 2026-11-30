-- | Port of @examples/renderer/01-clear@ from SDL3.
--
-- Creates a window and renderer, then clears the window to a different colour
-- every frame, fading smoothly between hues.
--
-- Written against 'AppM': the renderer is read as an effect and the frame has
-- no state to carry, so the callback says only what it does.
module Examples.Renderer01Clear (example) where

import SDL3.High
import SDL3.High.App.Types (AppM, liftApp, rendererOf)
import SDL3.High.Time qualified as Time

import Examples.Common

example :: Example
example =
  mkExampleM
    "examples/renderer/clear"
    (Size 640 480)
    (pure ())
    (\_ -> pure ())
    frame

-- | One frame: a colour that drifts through the spectrum.
frame :: AppM () ()
frame = do
  renderer <- rendererOf
  -- The C original uses SDL_GetTicks() / 1000 for monotonically growing
  -- seconds.
  milliseconds <- liftApp Time.ticksMS
  let seconds = fromIntegral milliseconds / 1000 :: Double
      channel phase = realToFrac (0.5 + 0.5 * sin (seconds + phase)) :: Float
  liftApp do
    setDrawColorFloat renderer (channel 0) (channel (2 * pi / 3)) (channel (4 * pi / 3)) 1
    clearWithCurrent renderer
