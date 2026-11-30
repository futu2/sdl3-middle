-- | Port of @examples/renderer/05-rectangles@ from SDL3.
--
-- Outlined and filled rectangles, singly and in batches, growing and shrinking
-- over a few seconds.
module Examples.Renderer05Rectangles (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..))

import SDL3.High
import SDL3.High.Time qualified as Time

windowWidth, windowHeight :: Int
windowWidth = 640
windowHeight = 480

example :: C.Example
example =
  C.mkExample
    "examples/renderer/rectangles"
    (Size (fromIntegral windowWidth) (fromIntegral windowHeight))
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          r = envRenderer env
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- A single outlined square.
      setDrawColor r (rgb 255 0 0)
      drawRect r (FRect 100 100 (100 + 100 * scale) (100 + 100 * scale))

      -- Three centred outlines drawn in one call.
      setDrawColor r (rgb 0 255 0)
      drawRects r
        [ let size = fromIntegral (i + 1) * 50
              side = size + size * scale
          in FRect ((640 - side) / 2) ((480 - side) / 2) side side
        | i <- [0 .. 2 :: Int]
        ]

      -- A filled rectangle.
      setDrawColor r (rgb 0 0 255)
      fillRect r (FRect 400 50 (100 + 100 * scale) (50 + 50 * scale))

      -- A row of filled rectangles along the bottom, tallest at the right.
      setDrawColor r (rgb 255 255 255)
      fillRects r
        [ let w = 640 / 16
              h = fromIntegral i * 8
          in FRect (fromIntegral i * w) (480 - h) w h
        | i <- [0 .. 15 :: Int]
        ]
