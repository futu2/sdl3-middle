-- | Port of @examples/renderer/03-lines@ from SDL3.
--
-- Individual lines, a connected polyline, and a fan of 360 random-coloured
-- spokes around a point — the renderer's line primitives.
module Examples.Renderer03Lines (example) where

import qualified Examples.Common as C

import Data.Word (Word8)

import SDL3.High
import Examples.Common (Env (..))
import SDL3.High.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/lines"
    (Size 640 480)
    (\_ -> pure ())
    (\_ _ _ -> pure ())
    \env () -> do
      let r = env.renderer
      setDrawColor r (rgb 100 100 100)
      clearWithCurrent r

      -- Individually drawn brown lines.
      setDrawColor r (rgb 127 49 32)
      drawLine r 240 450 400 450
      drawLine r 240 356 400 356
      drawLine r 240 356 240 450
      drawLine r 400 356 400 450

      -- A connected polyline in one batch.
      setDrawColor r (rgb 0 255 0)
      drawLines r [(100, 354), (220, 230), (140, 230), (320, 100), (500, 230), (420, 230), (540, 354), (400, 354), (100, 354)]

      -- A fan of spokes whose colours change every frame, which is what
      -- animates this example.
      ms <- Time.ticksMS
      let seed = fromIntegral (ms `div` 16) :: Int
      mapM_ (spoke r seed) [0 .. 359]

spoke :: Renderer -> Int -> Int -> IO ()
spoke r seed i = do
  let spokeLength = 30.0
      x = 320.0
      y = 95.0 - spokeLength / 2
      radians = fromIntegral i * (pi / 180)
      tint k = fromIntegral ((seed * 37 + i * 11 + k * 53) `mod` 256) :: Word8
  setDrawColor r (rgb (tint 1) (tint 2) (tint 3))
  drawLine r x y (x + cos radians * spokeLength) (y + sin radians * spokeLength)
