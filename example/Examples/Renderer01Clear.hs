-- | Port of @examples/renderer/01-clear@ from SDL3.
--
-- Creates a window and renderer, then clears the window to a different colour
-- every frame, fading smoothly between hues.
module Examples.Renderer01Clear (example) where


import SDL3.High
import SDL3.High.Time qualified as Time
import Examples.Common

example :: Example
example =
  mkExample
    "examples/renderer/clear"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      -- The original uses `SDL_GetTicks() / 1000` for monotonically growing
      -- seconds.
      ms <- Time.ticksMS
      let seconds = fromIntegral ms / 1000 :: Double
          pick phase = realToFrac (0.5 + 0.5 * sin (seconds + phase)) :: Float
          renderer = envRenderer env
      setDrawColorFloat renderer (pick 0) (pick (2 * pi / 3)) (pick (4 * pi / 3)) 1
      clearWithCurrent renderer
