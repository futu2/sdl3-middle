-- | Port of @examples/renderer/14-viewport@ from SDL3.
--
-- A viewport limits where rendering can happen and moves the origin. It does
-- not scale, which the third draw illustrates by clipping.
module Examples.Renderer14Viewport (example) where

import Examples.Common qualified as C
import Examples.Common (sampleTexture)

import SDL3.Middle

example :: C.Example
example =
  C.mkExample
    "examples/renderer/viewport"
    (Size 640 480)
    (\env -> sampleTexture env.renderer)
    (\_ _ _ -> pure ())
    \env texture -> do
      Size w h <- getTextureSize texture
      let r = env.renderer
          box = FRect 0 0 (fromIntegral w) (fromIntegral h)
      setDrawColor r (rgb 0 0 0)
      clearWithCurrent r

      -- The whole window, origin at the top left.
      setViewport r Nothing
      drawTextureAt r texture box

      -- Bottom-right quarter.
      setViewport r (Just (Rect 320 240 320 240))
      drawTextureAt r texture box

      -- Bottom-left 20%, which clips the texture's width.
      setViewport r (Just (Rect 0 384 128 96))
      drawTextureAt r texture box

      -- A viewport starting inside the window: drawing above it is clipped.
      setViewport r (Just (Rect 100 200 640 480))
      drawTextureAt r texture (FRect 0 (-50) (fromIntegral w) (fromIntegral h))

      disableViewport r
