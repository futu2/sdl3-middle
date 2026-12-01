-- | Port of @examples/renderer/02-primitives@ from SDL3.
--
-- A filled rectangle, a batch of points, an outlined rectangle, and two
-- crossing lines — one example of each primitive the renderer offers.
module Examples.Renderer02Primitives (example) where


import SDL3.Middle
import Examples.Common

example :: Example
example =
  mkExample
    "examples/renderer/primitives"
    (Size 640 480)
    (\_ -> pure points)
    (\_ _ _ -> pure ())
    \env _ -> do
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
 where
  -- The C original seeds these with SDL_randf(); fixed values keep the output
  -- reproducible and avoid needing SDL's RNG.
  points :: [FPoint]
  points = [FPoint (sx * 440 + 100) (sy * 280 + 100) | (sx, sy) <- seeds]
  seeds :: [(Float, Float)]
  seeds =
    [ (0.11, 0.31), (0.42, 0.67), (0.73, 0.22), (0.28, 0.84)
    , (0.61, 0.47), (0.87, 0.71), (0.19, 0.58), (0.53, 0.13)
    , (0.76, 0.91), (0.35, 0.36), (0.92, 0.05), (0.07, 0.95)
    ]
