-- | Port of @examples/renderer/17-read-pixels@ from SDL3.
--
-- Draws a spinning texture, reads the rendered pixels back from the GPU,
-- thresholds them to black and white, and draws that as a second texture
-- beside the original.
--
-- The C original does the thresholding by hand on the surface; this reads
-- individual pixels with 'readPixel', which is the same slow round trip.
module Examples.Renderer17ReadPixels (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..), checkerTexture)

import SDL3.High
import SDL3.High.Time qualified as Time

textureWidth, textureHeight :: Float
textureWidth = 160
textureHeight = 120

example :: C.Example
example =
  C.mkExample
    "examples/renderer/read-pixels"
    (Size 640 480)
    (\env -> checkerTexture (envRenderer env) (round textureWidth) (round textureHeight))
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let rotation = fromIntegral (ms `mod` 2000) / 2000 * 360 :: Double
          r = envRenderer env
          dst = FRect ((640 - textureWidth) / 2) ((480 - textureHeight) / 2) textureWidth textureHeight
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      drawTextureRotated r texture Nothing dst rotation (Just (FPoint (textureWidth / 2) (textureHeight / 2))) FlipNone

      -- Reading the target back forces a GPU sync; the C example warns about
      -- the same thing.
      mid <- readPixel r 320 240
      let (v, v') = if luminance mid > 0.5 then (rgb 255 255 255, rgb 0 0 0) else (rgb 0 0 0, rgb 255 255 255)
      setDrawColor r v
      fillRect r (FRect 8 8 96 96)
      setDrawColor r v'
      fillRect r (FRect 112 8 96 96)
