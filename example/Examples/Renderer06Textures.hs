-- | Port of @examples/renderer/06-textures@ from SDL3.
--
-- Stamps the same texture three times, with the outer two sliding as time
-- passes.
--
-- The C original loads @sample.png@; the bindings do not include SDL_image,
-- so this generates a checkerboard instead.
module Examples.Renderer06Textures (example) where

import Examples.Common qualified as C
import Examples.Common (Env (..), checkerTexture)

import SDL3.High
import SDL3.High.Time qualified as Time

textureWidth, textureHeight :: Int
textureWidth = 160
textureHeight = 120

example :: C.Example
example =
  C.mkExample
    "examples/renderer/textures"
    (Size 640 480)
    (\env -> checkerTexture (envRenderer env) textureWidth textureHeight)
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let scale = C.oscillatingScale ms
          r = envRenderer env
          w = fromIntegral textureWidth
          h = fromIntegral textureHeight
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- Top left, sliding horizontally.
      drawTextureAt r texture (FRect (100 * scale) 0 w h)
      -- Centred, static.
      drawTextureAt r texture (FRect ((640 - w) / 2) ((480 - h) / 2) w h)
      -- Bottom right, sliding the other way.
      drawTextureAt r texture (FRect ((640 - w) - 100 * scale) (480 - h) w h)
