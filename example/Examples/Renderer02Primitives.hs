-- | Port of @examples/renderer/02-primitives@ from SDL3.
--
-- A filled rectangle, a batch of points, an outlined rectangle, and two
-- crossing lines — one example of each primitive the renderer offers.
module Examples.Renderer02Primitives (example) where


import Control.Monad (replicateM)
import SDL3.Middle
import Examples.Common

example :: Example
example =
  mkExample
    "examples/renderer/primitives"
    (Size 640 480)
    (\_ -> replicateM 500 (FPoint <$> ((+ 100) . (* 440) <$> randFloat) <*> ((+ 100) . (* 280) <$> randFloat)))
    (\_ _ _ -> pure ())
    \env points -> do
      let renderer = env.renderer
      setDrawColor renderer (rgb 33 33 33)
      clearWithCurrent renderer

      setDrawColor renderer (rgb 0 0 255)
      fillRect renderer (FRect 100 100 440 280)

      setDrawColor renderer (rgb 255 0 0)
      drawPoints renderer [(pt.x, pt.y) | pt <- points]

      setDrawColor renderer (rgb 0 255 0)
      drawRect renderer (FRect 130 130 380 220)

      setDrawColor renderer (rgb 255 255 0)
      drawLine renderer 0 0 640 480
      drawLine renderer 0 480 640 0
