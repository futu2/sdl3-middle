-- | Port of @examples/renderer/11-color-mods@ from SDL3.
--
-- The same texture stamped three times with different colour modulations: a
-- fixed blue tint, a cycling tint, and a fixed red tint.
module Examples.Renderer11ColorMods (example) where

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
    "examples/renderer/color-mods"
    (Size 640 480)
    (\env -> checkerTexture (envRenderer env) (round textureWidth) (round textureHeight))
    (\_ _ _ -> pure ())
    \env texture -> do
      ms <- Time.ticksMS
      let seconds = fromIntegral ms / 1000 :: Double
          wave phase = realToFrac (0.5 + 0.5 * sin (seconds + phase)) :: Float
          r = envRenderer env
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- Top left: only blue survives the modulation.
      setTextureColorMod texture 0 0 1
      drawTextureAt r texture (FRect 0 0 textureWidth textureHeight)

      -- Centre: cycles through hues.
      setTextureColorMod texture (wave 0) (wave (2 * pi / 3)) (wave (4 * pi / 3))
      drawTextureAt r texture (FRect ((640 - textureWidth) / 2) ((480 - textureHeight) / 2) textureWidth textureHeight)

      -- Bottom right: only red survives.
      setTextureColorMod texture 1 0 0
      drawTextureAt r texture (FRect (640 - textureWidth) (480 - textureHeight) textureWidth textureHeight)
