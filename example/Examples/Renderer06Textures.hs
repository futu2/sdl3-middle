-- | Port of @examples/renderer/06-textures@ from SDL3.
--
-- Stamps the same texture three times, with the outer two sliding as time
-- passes.
module Examples.Renderer06Textures (example) where

import Examples.Common qualified as C
import Examples.Common (sampleTexture)

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/textures"
    (Size 640 480)
    (\env -> sampleTexture env.renderer)
    (\_ _ _ -> pure ())
    \env texture -> do
      Size pixelsWide pixelsHigh <- getTextureSize texture
      let textureWidth = fromIntegral pixelsWide
          textureHeight = fromIntegral pixelsHigh
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          r = env.renderer
          w = textureWidth
          h = textureHeight
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- Top left, sliding horizontally.
      drawTextureAt r texture (FRect (100 * scale) 0 w h)
      -- Centred, static.
      drawTextureAt r texture (FRect ((640 - w) / 2) ((480 - h) / 2) w h)
      -- Bottom right, sliding the other way.
      drawTextureAt r texture (FRect ((640 - w) - 100 * scale) (480 - h) w h)
