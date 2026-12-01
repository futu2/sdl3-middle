-- | Port of @examples/renderer/08-rotating-textures@ from SDL3.
--
-- The texture spins once every two seconds around its own centre.
module Examples.Renderer08RotatingTextures (example) where

import Examples.Common qualified as C
import Examples.Common (sampleTexture)

import SDL3.Middle
import SDL3.Middle.Time qualified as Time

example :: C.Example
example =
  C.mkExample
    "examples/renderer/rotating-textures"
    (Size 640 480)
    (\env -> sampleTexture env.renderer)
    (\_ _ _ -> pure ())
    \env texture -> do
      Size pixelsWide pixelsHigh <- getTextureSize texture
      let textureWidth = fromIntegral pixelsWide
          textureHeight = fromIntegral pixelsHigh
      ms <- Time.ticksMS
      let phase = fromIntegral (ms `mod` 2000) :: Double
          rotation = phase / 2000 * 360
          w = textureWidth
          h = textureHeight
          r = env.renderer
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r
      drawTextureRotated
        r
        texture
        Nothing
        (FRect ((640 - w) / 2) ((480 - h) / 2) w h)
        rotation
        (Just (FPoint (w / 2) (h / 2)))
        FlipNone
