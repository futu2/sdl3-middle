-- | Port of @examples/renderer/09-scaling-textures@ from SDL3.
--
-- The texture grows and shrinks around the centre, driven by the shared
-- oscillating scale.
module Examples.Renderer09ScalingTextures (example) where

import Examples.Common qualified as C
import Examples.Common (sampleTexture)

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/scaling-textures"
    (Size 640 480)
    (\env -> sampleTexture env.renderer)
    (\_ _ _ -> pure ())
    \env texture -> do
      Size pixelsWide pixelsHigh <- getTextureSize texture
      let textureWidth = fromIntegral pixelsWide
          textureHeight = fromIntegral pixelsHigh
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          w = textureWidth + textureWidth * scale
          h = textureHeight + textureHeight * scale
          r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      drawTextureAt r texture (FRect ((640 - w) / 2) ((480 - h) / 2) w h)
