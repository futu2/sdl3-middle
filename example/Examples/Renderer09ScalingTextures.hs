-- | Port of @examples/renderer/09-scaling-textures@ from SDL3.
--
-- The texture grows and shrinks around the centre, driven by the shared
-- oscillating scale.
module Examples.Renderer09ScalingTextures (example) where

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
    "examples/renderer/scaling-textures"
    (Size 640 480)
    (\env -> checkerTexture (envRenderer env) (round textureWidth) (round textureHeight))
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          w = textureWidth + textureWidth * scale
          h = textureHeight + textureHeight * scale
          r = envRenderer env
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      drawTextureAt r texture (FRect ((640 - w) / 2) ((480 - h) / 2) w h)
